;;; emacsvox-terminal-editor-text.el --- Compare visible editor text  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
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

;; Readers locate editable windows and supply their margins in cells.
;; Compare those rows and positions without consulting a live terminal,
;; a particular editor or the speech preferences.

;;; Code:

(require 'emacsvox-terminal-output)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--editor-input-limit 128)
(defconst emacsvox-terminal--editor-input-timeout 3.0
  "Seconds to associate input with an SSH redraw, without polling.")

(defun emacsvox-terminal--editor-line (screen row window)
  "Return the visible portion of ROW in WINDOW on SCREEN."
  (when-let* ((line (and (natnump row) (nth row (plist-get screen :rows)))))
    (if window (truncate-string-to-width line (cdr window) (car window)) line)))

(defun emacsvox-terminal--editor-point (screen window line margin)
  "Describe the editable part of LINE in WINDOW at the cursor on SCREEN.
MARGIN counts leading cells occupied by a line number or field label.
Keep both the cell column and the string offset for wide characters."
  (let* ((left (or (car window) 0))
         (column (- (plist-get screen :cursor-column) left (or margin 0)))
         (bounds (if margin (cons (+ left margin) (or (cdr window) (car (plist-get screen :size)))) window)))
    (when (>= column 0)
      (when margin
        (let ((width (string-width line)))
          (setq line (if (>= margin width) "" (truncate-string-to-width line width margin)))))
      (list :row (plist-get screen :cursor-row) :column column :window window
            :text-window bounds :line line :index (length (truncate-string-to-width line column))))))

(defun emacsvox-terminal--editor-row-text (line)
  "Return a bounded spoken form of an editor LINE, including an empty row."
  (or (emacsvox-terminal--bounded-output (list (string-trim-right line))) "blank"))

(defun emacsvox-terminal--editor-navigation-line (point)
  "Return a bounded row at POINT with the file indentation in columns."
  (let* ((text (emacsvox-terminal--editor-row-text (plist-get point :line)))
         (first (string-match "[^ ]" text)))
    (if (and first (> first 0)) (propertize text 'emacsvox-terminal--editor-part first) text)))

(defun emacsvox-terminal--editor-character (character)
  "Mark CHARACTER for naming when presenting a compound result."
  (propertize (char-to-string character) 'emacsvox-terminal--editor-part 'character))

(defun emacsvox-terminal--editor-deletion (text)
  "Return a character or a sequence of visibly removed cells from TEXT."
  (if (length= text 1) (list 'deletion (aref text 0)) (list 'removed text)))

(defun emacsvox-terminal--editor-row-deletion (before after backward)
  "Describe a deletion proved by BEFORE and AFTER on the same row.
For BACKWARD deletion the cursor bounds the removed span.  Otherwise
check both changes in visible width and changes excluding terminal padding."
  (let* ((a (plist-get before :line)) (b (plist-get after :line))
         (i (plist-get before :index)) (j (plist-get after :index))
         (start (if backward j i)) (trimmed (string-trim-right b))
         (ends (if backward (list i)
                 (list (+ i (- (length (string-trim-right a)) (length trimmed)))
                       (+ i (- (length a) (length b)))))))
    (when (= (plist-get before :row) (plist-get after :row))
      (cl-loop for end in ends
               when (and (<= 0 start) (< start end) (<= end (length a))
                         (equal (string-trim-right (concat (substring a 0 start) (substring a end)))
                                trimmed))
               return (emacsvox-terminal--editor-deletion (substring a start end))))))

(defun emacsvox-terminal--editor-indent-p (before after)
  "Whether only whitespace was inserted up to the cursor from BEFORE to AFTER."
  (let ((a (plist-get before :line)) (b (plist-get after :line))
        (i (plist-get before :index)) (j (plist-get after :index)))
    (and (= (plist-get before :row) (plist-get after :row)) (< i j) (<= j (length b))
         (equal (substring a 0 i) (substring b 0 i))
         (string-blank-p (substring b i j))
         (equal (string-trim-right (substring a i)) (string-trim-right (substring b j))))))

(defun emacsvox-terminal--editor-joined-p (before after)
  "Whether the text at BEFORE has joined the preceding row at AFTER."
  (and (= (1+ (plist-get after :row)) (plist-get before :row))
       (string-suffix-p (string-trim-right (plist-get before :line))
                        (string-trim-right (plist-get after :line)))))

(defun emacsvox-terminal--editor-split-line (before after old new)
  "Return the completed line if BEFORE and AFTER show a split in OLD and NEW.
At the lower edge the cursor can stay on the same row.  Check the
completed prefix and the shift above it before reporting that split."
  (let* ((row (plist-get before :row)) (target (plist-get after :row))
         (a (plist-get before :line)) (i (plist-get before :index))
         (window (plist-get after :text-window))
         (completed (emacsvox-terminal--editor-line new (1- target) window)))
    (when (and completed
               (string-suffix-p (string-trim-right (substring a i))
                                (string-trim-right (plist-get after :line)))
               (or (= target (1+ row))
                   (and (= target row)
                        (equal (string-trim-right (substring a 0 i)) (string-trim-right completed))
                        (let ((prior (emacsvox-terminal--editor-line old (1- row) (plist-get before :text-window))))
                          (and (not (equal prior completed))
                               (equal prior (emacsvox-terminal--editor-line new (- target 2) window)))))))
      (emacsvox-terminal--editor-row-text completed))))

(defun emacsvox-terminal--editor-echo (keys before after old new replace &optional changing)
  "Match the visible inserted text between BEFORE and AFTER to a prefix of KEYS.
OLD and NEW are the public screens.  REPLACE permits a visible overwrite.
CHANGING permits a change operator to remove text before the insertion."
  (let* ((a (plist-get before :line)) (b (plist-get after :line))
         (start (plist-get before :index)) (end (plist-get after :index))
         (row (plist-get before :row)) (target (plist-get after :row))
         (width (car (plist-get old :size))))
    (when (and (= (1+ row) target) (null (plist-get before :window))
               (>= (+ (plist-get old :cursor-column) (length keys)) (1- width)))
      (let ((wrapped (nth row (plist-get new :rows))))
        (when (>= (string-width wrapped) (1- width))
          (setq end (+ (length wrapped) end) b (concat wrapped b) target row))))
    (when (and (= row target) (< start end) (<= end (length b))
               (not (equal a b)) (<= (- end start) (length keys))
               (eq t (compare-strings a 0 start b 0 start))
               (or replace
                   (and changing
                        (string-suffix-p (string-trim-right (substring b end))
                                         (string-trim-right (substring a start))))
                   (equal (string-trim-right (substring a start))
                          (string-trim-right (substring b end)))))
      (let* ((inserted (substring b start end))
             (size (length inserted)))
        (when (equal (string-to-list inserted) (seq-take keys size))
          (cons inserted (nthcdr size keys)))))))

(defun emacsvox-terminal--editor-row-motion-p (old new from to window direction)
  "Check a move from FROM to TO in WINDOW between OLD and NEW.
At a scrolling edge, two distinct rows must have shifted together."
  (let ((step (if (eq direction 'down) 1 -1)))
    (cond
     ((> (* step (- to from)) 0)
      (cl-loop for row from (min from to) to (max from to)
               always (equal (emacsvox-terminal--editor-line old row window)
                             (emacsvox-terminal--editor-line new row window))))
     ((= from to)
      (let* ((near (- to step)) (far (- to (* 2 step)))
             (a (emacsvox-terminal--editor-line old from window))
             (b (emacsvox-terminal--editor-line old near window)))
        (and a b (not (equal a b)) (not (equal a (emacsvox-terminal--editor-line new to window)))
             (equal a (emacsvox-terminal--editor-line new near window))
             (equal b (emacsvox-terminal--editor-line new far window))))))))

(provide 'emacsvox-terminal-editor-text)
;;; emacsvox-terminal-editor-text.el ends here
