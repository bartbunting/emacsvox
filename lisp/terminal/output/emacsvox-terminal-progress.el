;;; emacsvox-terminal-progress.el --- Recognise progress in rendered terminal rows  -*- lexical-binding: t; -*-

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

;; Follow a changing percentage or a bar through partial replacements.
;; Report surviving row positions to the collector.  Trim old fill only
;; when a confirmed edge distinguishes it from ordinary command output.

;;; Code:

(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-output)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--progress-tail nil
  "Marker pair around cells left by a progress bar or a percentage.")

(defvar-local emacsvox-terminal--collected-meter-width nil
  "Width of a visible progress bar in the pending burst.")

(defvar-local emacsvox-terminal--needs-meter-p nil
  "Whether following this redraw depends on confirming a progress bar.")

(defun emacsvox-terminal--clear-meter-evidence ()
  "Discard the current burst's width and any need to confirm a meter.
Keep the markers while a partial replacement can cross bursts."
  (setq emacsvox-terminal--collected-meter-width nil
        emacsvox-terminal--needs-meter-p nil))

(defun emacsvox-terminal--unconfirmed-meter-p ()
  "Whether a provisional redraw still lacks a confirmed meter."
  (and emacsvox-terminal--needs-meter-p (not emacsvox-terminal--collected-meter-width)))

(defun emacsvox-terminal--forget-progress-tail ()
  "Release any markers tracking the remaining cells of a meter."
  (when emacsvox-terminal--progress-tail
    (set-marker (car emacsvox-terminal--progress-tail) nil)
    (set-marker (cdr emacsvox-terminal--progress-tail) nil)
    (setq emacsvox-terminal--progress-tail nil)))

(defun emacsvox-terminal--meter-fill-start (begin end text)
  "Find a possible meter remnant in redacted TEXT from BEGIN to END.
Require a distinct style run containing only fill and a closing
edge.  Ignore wrapped, shortened and joined lines."
  (when-let* (((= (length text) (- end begin)))
              ((string-match-p (rx (or "]" "|") (* blank) string-end) text))
              (cut (previous-single-property-change end 'face nil begin))
              ((> cut begin))
              (index (- cut begin))
              ((not (memq (aref text (1- index)) '(?\[ ?|))))
              ((string-match-p (concat "\\`" emacsvox-terminal--progress-fill "[[:blank:]]*\\'")
                               (substring text index))))
    index))

(defun emacsvox-terminal--meter-edge-p (text)
  "Whether TEXT reaches the observed meter's right edge, excluding padding."
  (eql (length (string-trim-right text)) emacsvox-terminal--collected-meter-width))

(defun emacsvox-terminal--moving-fill-width (text cut rows)
  "Check for a moving fill boundary after CUT in TEXT and earlier ROWS.
An entire meter can appear and disappear in one update.  Require two
distinct style runs with a change inside their overlapping fill, then
at least three unchanged cells and the same closing edge."
  (when-let* ((previous (seq-find #'consp rows))
              (old (string-trim-right (car previous)))
              (new (string-trim-right text))
              (width (length new))
              ((= width (length old)))
              (start (max cut (cdr previous)))
              (change (cl-mismatch old new :start1 start :start2 start :from-end t))
              ((and (<= (+ change 5) width)
                    (= (aref old change) (aref old (1+ change))))))
    width))

(defun emacsvox-terminal--confirmed-meter-cut-p (text cut rows)
  "Whether TEXT ends in meter cells from CUT, confirmed by earlier ROWS."
  (unless emacsvox-terminal--collected-meter-width
    (setq emacsvox-terminal--collected-meter-width (emacsvox-terminal--moving-fill-width text cut rows)))
  (emacsvox-terminal--meter-edge-p text))

(defun emacsvox-terminal--finish-output-row (row)
  "Read ROW through its last new cell if a meter confirmed the right edge."
  (if (consp row)
      (if (emacsvox-terminal--meter-edge-p (car row)) (substring (car row) 0 (cdr row)) (car row))
    row))

(defun emacsvox-terminal--meter-bounds (end)
  "Return the bounds of a visible progress bar on this row up to END."
  (let ((begin (pos-bol)) (stop (min end (pos-eol))))
    (and (< begin stop)
         (save-excursion (goto-char begin) (search-forward "%" stop t))
         (emacsvox-terminal--progress-bar-p (car (emacsvox-terminal--display-content begin stop nil)))
         (save-excursion
           (goto-char stop)
           (skip-chars-backward " \t" begin)
           (cons begin (point))))))

(defun emacsvox-terminal--percentage-bounds (end frontier status)
  "Locate a percentage matching STATUS at FRONTIER and ending at END.
The first percentage can be appended along with the command's newline.
A carriage return can precede the next write or follow the status.
Only the same visible row can authorise a replacement.  Never treat
a percentage as evidence of a graphical bar elsewhere on screen."
  (when (and frontier status (emacsvox-terminal--percentage-status-p status))
    (save-excursion
      (goto-char end)
      (let ((begin (pos-bol)))
        (and (or (= begin frontier) (= end frontier))
             (= (- end begin) (length status))
             (equal status (car (emacsvox-terminal--display-content begin end nil)))
             (cons begin end))))))

(defun emacsvox-terminal--output-tail (cursor end frontier)
  "Check the rendered tail from the cursor row's end CURSOR to END.
Return t for padding, the bounds of a single progress bar at the
eligible FRONTIER or below, or nil for an unrelated redraw."
  (save-excursion
    (goto-char cursor)
    (skip-chars-forward " \t\n" end)
    (if (= (point) end)
        (progn
          (goto-char cursor)
          (or (and frontier
                   (= (pos-bol) frontier)
                   (emacsvox-terminal--meter-bounds end))
              t))
      (when-let* ((bar (emacsvox-terminal--meter-bounds end)))
        (goto-char (cdr bar))
        (skip-chars-forward " \t\n" end)
        (and (= (point) end) bar)))))

(defun emacsvox-terminal--observe-meter-width (before cursor end)
  "Remember the width seen BEFORE rendering or now between CURSOR and END."
  (when-let* ((bar (if (consp before) before
                     (when (< cursor end)
                       (save-excursion
                         (goto-char end)
                         (skip-chars-backward " \t\n" cursor)
                         (when (> (point) cursor) (emacsvox-terminal--meter-bounds end)))))))
    (setq emacsvox-terminal--collected-meter-width (- (cdr bar) (car bar)))))

(defun emacsvox-terminal--track-progress-tail (bounds cursor)
  "Track a meter at BOUNDS through writes at CURSOR in several chunks.
The first marker follows inserted text.  The second stays at the
old right edge, so a replacement can itself end in dots or hashes."
  (unless (and emacsvox-terminal--progress-tail
               (= (cdr emacsvox-terminal--progress-tail) (cdr bounds))
               (<= (car bounds) (car emacsvox-terminal--progress-tail))
               (< (car emacsvox-terminal--progress-tail) (cdr bounds)))
    (emacsvox-terminal--forget-progress-tail)
    ;; A chunk can already have overwritten the first few cells.
    (let ((cut (if (< (car bounds) cursor (cdr bounds)) cursor (car bounds))))
      (setq emacsvox-terminal--progress-tail
            (cons (copy-marker cut t) (copy-marker (cdr bounds)))))))

(defun emacsvox-terminal--progress-start (cursor end tail frontier status)
  "Observe a meter before a write on the row ending at END.
CURSOR gives the write position when a meter is possible.
TAIL gives the bar bounds or permission to check a previous STATUS
at FRONTIER.  Report a row to watch or the empty row just above a
newly reserved meter.  The caller decides whether input owns it."
  (let ((bounds (if (consp tail) tail (emacsvox-terminal--percentage-bounds end frontier status))))
    (when bounds
      (emacsvox-terminal--track-progress-tail bounds cursor))
    (cond
     ((and bounds frontier (= (1+ cursor) (car bounds) frontier)
           (save-excursion (goto-char cursor) (and (bolp) (eolp))))
      (list :above cursor))
     ((and frontier emacsvox-terminal--progress-tail (= end (cdr emacsvox-terminal--progress-tail)))
      (save-excursion
        (goto-char end)
        (let ((begin (pos-bol)))
          (when (and (or (= begin frontier) (= end frontier))
                     (<= begin (car emacsvox-terminal--progress-tail) end))
            (list :start begin))))))))

(defun emacsvox-terminal--resume-progress-row (begin anchor frontier)
  "Return BEGIN for a replacement at FRONTIER up to the edge ANCHOR.
A write at the first cell advances the left marker.  A plain append
leaves it in place and starts at the ordinary output boundary."
  (when (and begin emacsvox-terminal--progress-tail
             (<= begin anchor)
             (= anchor (cdr emacsvox-terminal--progress-tail))
             (or (= begin anchor) (< begin (car emacsvox-terminal--progress-tail)))
             (or (= begin frontier) (= anchor frontier))
             (save-excursion (goto-char begin) (bolp)))
    begin))

(defun emacsvox-terminal--meter-rows (display end frontier)
  "Locate possible meter rows near FRONTIER between DISPLAY and END.
The program can start on the unfinished row, reserve it and write
above it, or clear the final bar and reuse that row for output."
  (when (and frontier (< display frontier))
    (save-excursion
      (goto-char (1- frontier))
      (when (eq (char-after) ?\n)
        (cons (1+ (point))
              (cond ((bolp) (point))
                    ((= end frontier)
                     (car (emacsvox-terminal--meter-bounds end)))))))))

(defun emacsvox-terminal--resume-meter-row (begin rows frontier)
  "Return a surviving position in ROWS at or above FRONTIER after a redraw.
Only check rows still in the buffer from BEGIN.  A tentative match
needs a confirmed meter before the burst is ready for speech."
  (when rows
    (let* ((above (cdr rows))
           (position
            (cond
             ((= (car rows) frontier) (car rows))
             ((and above (<= begin above)
                   (save-excursion
                     (goto-char above)
                     (and (bolp)
                          (or (= above frontier)
                              (and (< (1+ above) frontier) (= (1+ (pos-eol)) frontier))))))
              above))))
      (when position (setq emacsvox-terminal--needs-meter-p t))
      position)))

(defun emacsvox-terminal--completed-row-end (begin end status)
  "Exclude untouched meter cells from BEGIN to END after a confirmed STATUS."
  (let ((tail emacsvox-terminal--progress-tail))
    (if (and tail (<= (cdr tail) end))
        (prog1 (if (and (<= begin (car tail) (cdr tail))
                        ;; An unchanged first percentage is ordinary
                        ;; output until a newline completes it.  Only
                        ;; drop a bar or an already recognised status.
                        (or (< begin (car tail)) emacsvox-terminal--collected-meter-width
                            status)
                        (save-excursion
                          (goto-char (cdr tail))
                          (skip-chars-forward " \t" end)
                          (= (point) end)))
                   (marker-position (car tail))
                 end)
          (emacsvox-terminal--forget-progress-tail))
      end)))

(provide 'emacsvox-terminal-progress)
;;; emacsvox-terminal-progress.el ends here
