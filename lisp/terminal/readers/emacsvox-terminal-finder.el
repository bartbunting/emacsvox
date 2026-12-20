;;; emacsvox-terminal-finder.el --- Read the current finder selection  -*- lexical-binding: t; -*-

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

;; The query retains the cursor while the result highlight moves.
;; Work on already redacted rows and require agreement between the
;; prompt, the match count and the highlighted choice. Do not parse
;; the launching command or the contents of a preview.

;;; Code:

(require 'emacsvox-terminal-snapshot)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--finder-choice (screen lines first width)
  "Find one highlighted choice in LINES from FIRST within WIDTH of SCREEN.
The default fzf pointer can be identical on every row. Only the selected
text is inverse, sometimes split into several runs by match highlighting."
  (let ((starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
        found)
    (catch 'ambiguous
      (cl-loop for line in lines for row from first
               when (and line (string-match-p (rx string-start (any "▌>▏▶") blank) line))
               do (when-let* ((cut (emacsvox-terminal--column-index line width))
                              ((> cut 2))
                              (name (string-trim-right (substring line 2 cut)))
                              ((not (string-blank-p name)))
                              (start (+ (aref starts row) 2))
                              (end (+ start (length name)))
                              ((emacsvox-terminal--inverse-range-p screen start end)))
                    (when (or found (emacsvox-terminal--snapshot-range-concealed-p screen start end))
                      (throw 'ambiguous nil))
                    (setq found (list :choice name :selected-row row))))
      found)))

(defun emacsvox-terminal--finder-display (screen area &optional _evidence)
  "Read a full or partial height fzf display from AREA of SCREEN.
Only consider the list adjacent to a query at the terminal cursor.
Use the separator to cut the preview away even when it contains a
second list or a matching prompt."
  (when-let* ((rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              (line (nth row rows))
              ((string-prefix-p "> " line))
              (column (plist-get screen :cursor-column))
              ((>= column 2))
              (top (plist-get area :top))
              (bottom (min (length rows) (plist-get area :bottom)))
              ((<= top row (1- bottom)))
              (info (seq-find
                     (lambda (n)
                       (and (<= top n (1- bottom))
                            (string-match (rx string-start (+ blank) (group (+ digit))
                                              "/" (group (+ digit)) (+ blank) (+ (any "─-")))
                                          (nth n rows))))
                     (list (1- row) (1+ row))))
              (bar (nth info rows))
              (matches (string-to-number (match-string 1 bar)))
              (total (string-to-number (match-string 2 bar)))
              ((<= matches total))
              (width (match-end 0))
              ((<= column width))
              (end (emacsvox-terminal--column-index line width))
              (offset (emacsvox-terminal--column-index line column))
              ((<= 2 offset end))
              (start (emacsvox-terminal--snapshot-row-start screen row))
              ;; A progress fraction in ordinary shell output can sit
              ;; above a greater-than prompt. Require the styled field.
              ((cl-some (lambda (run)
                          (and (<= (car run) start) (< start (cadr run))
                               (memq 'bold (plist-get (caddr run) :traits))))
                        (plist-get screen :styles)))
              ((not (emacsvox-terminal--snapshot-range-concealed-p screen start (+ start end))))
              (field (substring line 2 (max offset (length (string-trim-right (substring line 0 end))))))
              (first (if (< info row) (max top (- info matches)) (1+ info)))
              (last (if (< info row) info (min bottom (+ first matches))))
              (choice (or (and (zerop matches) '(:choice nil))
                          (emacsvox-terminal--finder-choice
                           screen (emacsvox-terminal--list-slice rows first last) first width)
                          '(:incomplete t))))
    (append (list :kind 'finder :row row :field field :point (- offset 2)
                  :matches matches :total total) choice)))

(defun emacsvox-terminal--finder-result (before after operation)
  "Return a settled finder result for OPERATION from BEFORE to AFTER.
An edit speaks the new selection and count. Movement speaks only the
choice. A preview redraw cannot satisfy either action."
  (let ((choice (plist-get after :choice))
        (matches (plist-get after :matches)))
    (cond
     ((eq operation 'move)
      (when (and choice
                 (equal (plist-get before :field) (plist-get after :field))
                 (or (not (equal choice (plist-get before :choice)))
                     (not (equal (plist-get before :selected-row) (plist-get after :selected-row)))))
        choice))
     ((or (eq operation 'open)
          (and (eq operation 'edit)
               (not (equal (plist-get before :field) (plist-get after :field)))
               (or (not (equal choice (plist-get before :choice)))
                   (not (equal matches (plist-get before :matches))))))
      (if choice
          (format "%s, %d %s" choice matches (if (= matches 1) "match" "matches"))
        "No matches")))))

(defun emacsvox-terminal--finder-key (_activity event action direction)
  "Interpret EVENT with editing ACTION and DIRECTION in the finder."
  (cond
   ((eq action 'submit) 'accept)
   ((memq event '(escape 27 3 7)) 'cancel)
   ((or (memq direction '(up down)) (memq event '(14 16 prior next))) 'move)
   ((or action (and (characterp event) (>= event 32))) 'edit)))

(defun emacsvox-terminal--finder-describe (activity _screen)
  "Describe the filter and current choice in ACTIVITY, skipping the preview."
  (let ((field (plist-get activity :field)))
    (list :rows (delq nil (list (unless (string-empty-p field) (concat "Filter " field))
                                (emacsvox-terminal--finder-result nil activity 'open))))))

(defun emacsvox-terminal--finder-resume-offset (activity old row _line)
  "Find where the shell can overwrite the query in ROW of OLD after ACTIVITY."
  (when (and (plist-get activity :field) (eql row (plist-get old :cursor-row)))
    (emacsvox-terminal--column-index (nth row (plist-get old :rows)) (plist-get old :cursor-column))))

(defun emacsvox-terminal--finder-accepted-rows (activity line)
  "Check LINE for the accepted choice next to the old query in ACTIVITY.
GNU Screen can print the result there without an alternate buffer."
  (when-let* ((choice (plist-get activity :choice))
              (field (plist-get activity :field))
              (point (plist-get activity :point))
              ((equal line (concat "> " (substring field 0 point) choice))))
    (list choice)))

(provide 'emacsvox-terminal-finder)
;;; emacsvox-terminal-finder.el ends here
