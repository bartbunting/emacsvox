;;; emacsvox-terminal-midnight-commander-dialogue.el --- Read Midnight Commander controls  -*- lexical-binding: t; -*-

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

;; The panel selection can stay visible behind a question. Within a
;; confirmed Midnight Commander display, use the frame around the cursor
;; to find the focused control. Menus leave the cursor outside their
;; frame, so follow the highlight shared by the menu title and item.

;;; Code:

(require 'emacsvox-terminal-snapshot)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--mc-box (rows left right &optional clipped)
  "Read a box from ROWS between columns LEFT and RIGHT inclusive.
Start below the top border. Preserve the width and position of each
interior line so the cursor can distinguish neighbouring controls.
With CLIPPED, accept intact sides down to the last row of a pane."
  (let (lines)
    (cl-loop for row in rows
             for line = (emacsvox-terminal--column-slice row left (1+ right))
             unless (and line (= (string-width line) (1+ (- right left)))) return nil
             when (string-match-p (rx string-start (any "└+") (+ (any "─-")) (any "┘+") string-end) line)
             return (nreverse lines)
             ;; A scrolling list puts its thumb and arrows in the right border.
             unless (and (memq (aref line 0) '(?│ ?├ ?|))
                         (memq (aref line (1- (length line))) '(?│ ?┤ ?| ?* ?^ ?v))) return nil
             do (push (substring line 1 -1) lines)
             finally return (and clipped (nreverse lines)))))

(defconst emacsvox-terminal--mc-flag
  (rx (or (seq "[" (any " xX") "]") (seq "(" (any " *") ")")) (+ blank))
  "A checkbox or radio button before its label.")

(defun emacsvox-terminal--mc-option (line point)
  "Describe the option at POINT in LINE, including its current state."
  (when-let* (((> point 0))
              ((string-match emacsvox-terminal--mc-flag line (1- point)))
              ((= (match-beginning 0) (1- point)))
              (start (match-end 0))
              (label (string-trim (substring line start (string-match emacsvox-terminal--mc-flag line start))))
              ((not (string-empty-p label))))
    (let ((radio (eq (aref line (1- point)) ?\())
          (off (eq (aref line point) ?\s)))
      (concat label ", " (if radio (if off "unselected" "selected") (if off "unchecked" "checked"))))))

(defun emacsvox-terminal--mc-button (line point)
  "Find a button enclosing POINT in LINE."
  (let ((pos 0) name)
    (while (and (not name)
                (string-match (rx "[" (? "<") (+ blank) (group (+? (not (any "[]"))))
                                  (+ blank) (? ">") "]") line pos))
      (setq pos (match-end 0))
      (when (<= (match-beginning 0) point (1- pos))
        (setq name (concat (string-trim (match-string 1 line)) " button"))))
    name))

(defun emacsvox-terminal--mc-input (line point label)
  "Read the visible field in LINE at POINT with the preceding LABEL."
  (when (and label (string-suffix-p ":" label) (>= point 1) (string-prefix-p " " line))
    (let* ((text (string-trim-right (string-remove-suffix "[^] " (substring line 1))))
           (pos (1- point))
           (value (if (> pos (length text)) (substring line 1 point) text)))
      (list :heading label :field value :point pos :replace-field t
            :item (concat label " " (if (string-empty-p value) "blank" value))))))

(defun emacsvox-terminal--mc-question (title lines stop)
  "Read TITLE and the question in LINES before STOP or the first rule."
  (let* ((words (cl-loop for line in lines for i below stop
                         for text = (string-trim line)
                         until (string-match-p (rx string-start (+ (any "─-")) string-end) text)
                         unless (or (string-empty-p text) (string-match-p emacsvox-terminal--mc-flag text))
                         collect text))
         (question (string-join words " ")))
    (cond
     ((string-empty-p question) title)
     ((string-prefix-p title question t) question)
     (t (concat title ". " question)))))

(defun emacsvox-terminal--mc-focus (title lines row column)
  "Read TITLE and the control at relative ROW and COLUMN inside LINES."
  (when-let* ((line (nth row lines))
              (point (emacsvox-terminal--column-index line column)))
    (when-let* ((control (if-let* ((item (or (emacsvox-terminal--mc-option line point) (emacsvox-terminal--mc-button line point))))
                             (list :item item)
                           (and (> row 0) (emacsvox-terminal--mc-input line point (string-trim (nth (1- row) lines)))))))
      (let* ((field (plist-get control :heading))
             (question (emacsvox-terminal--mc-question title lines (if field (1- row) row))))
        (append (list :role 'dialogue :title title :question question
                      :selection-id (list 'dialogue title row (or field (plist-get control :item))))
                control)))))

(defun emacsvox-terminal--mc-dialogue (screen top bottom)
  "Find a titled dialogue enclosing the cursor between TOP and BOTTOM of SCREEN."
  (when-let* ((y (plist-get screen :cursor-row)) ((< top y (- bottom 1)))
              (x (plist-get screen :cursor-column))
              (rows (plist-get screen :rows)))
    (cl-loop for i downfrom (1- y) to top
             for line = (nth i rows)
             thereis
             (when-let* (((string-match (rx (any "┌+") (+ (any "─-")) " "
                                            (group (+? nonl)) " " (+ (any "─-")) (any "┐+")) line))
                         (title (match-string 1 line))
                         (left (string-width (substring line 0 (match-beginning 0))))
                         (right (1- (string-width (substring line 0 (match-end 0)))))
                         ((or (< left x right) (string-suffix-p " menu" title)))
                         (lines (emacsvox-terminal--mc-box (emacsvox-terminal--list-slice rows (1+ i) bottom) left right))
                         ((< (- y i 1) (length lines))))
               (or (if (string-suffix-p " menu" title)
                       (when-let* ((starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
                                   (item (emacsvox-terminal--mc-menu-item screen (1+ i) left lines starts)))
                         (emacsvox-terminal--mc-menu-choice title item))
                     (emacsvox-terminal--mc-focus title lines (- y i 1) (- x left 1)))
                   '(:incomplete t))))))

(defun emacsvox-terminal--mc-dialogue-result (before after operation)
  "Read the question or focus change from BEFORE to AFTER for OPERATION."
  (cond
   ((or (memq operation '(open review))
        (not (eq (plist-get before :role) 'dialogue))
        (not (equal (plist-get before :title) (plist-get after :title))))
    (concat (plist-get after :question) "\n" (plist-get after :item)))
   ((not (equal (plist-get before :selection-id) (plist-get after :selection-id)))
    (plist-get after :item))))

(defun emacsvox-terminal--mc-menu-heading (bar offset runs)
  "Find the one highlighted heading on BAR at OFFSET in RUNS.
Skip the initial letter. Its shortcut can have a different colour."
  (let ((pos 0) (plain (emacsvox-terminal--range-highlight runs offset (1+ offset))) found)
    (while (string-match (rx (+ alpha)) bar pos)
      (setq pos (match-end 0))
      (let* ((end (+ offset pos))
             (style (emacsvox-terminal--range-highlight runs (1- end) end)))
        (when (and style (not (equal style plain)))
          (push (list (match-string 0 bar) style) found))))
    (and (length= found 1) (car found))))

(defun emacsvox-terminal--mc-menu-item (screen first left lines starts &optional style)
  "Find one highlighted item in LINES at FIRST row and LEFT border.
Use row STARTS from SCREEN. A pull-down shares STYLE with its heading.
Elsewhere look for a highlight inside the padding of a list row."
  (let ((runs (plist-get screen :styles)) found)
    (cl-loop for line in lines for row in (nthcdr first (plist-get screen :rows))
             for y from first below (length starts)
             for start = (+ (aref starts y) (emacsvox-terminal--column-index row (1+ left)))
             for end = (+ start (length line))
             for edge = (emacsvox-terminal--range-highlight runs start (1+ start))
             when (and (not (string-blank-p line))
                       (if style
                           (and (equal style edge) (equal style (emacsvox-terminal--range-highlight runs (1- end) end)))
                         (when-let* ((inner (emacsvox-terminal--range-highlight runs (1+ start) (1- end))))
                           (not (equal inner edge)))))
             do (push (string-join (split-string (string-trim line) (rx (>= 2 blank))) ", ") found))
    (and (length= found 1) (car found))))

(defun emacsvox-terminal--mc-menu-choice (title item)
  "Identify the selected ITEM under TITLE, including a closed menu heading."
  (list :role 'menu :title title :item item :selection-id (list 'menu title item)))

(defun emacsvox-terminal--mc-menu (screen top bottom starts)
  "Use row STARTS to find a menu between TOP and BOTTOM of panel SCREEN."
  (when-let* ((runs (plist-get screen :styles))
              (rows (plist-get screen :rows))
              (heading (emacsvox-terminal--mc-menu-heading (nth top rows) (aref starts top) runs)))
    (let* ((title (car heading)) (line (nth (1+ top) rows))
           (open (string-match (rx (any "┌+") (+ (any "─-")) (any "┐+")) line))
           (item (when-let* ((left (and open (string-width (substring line 0 open))))
                             (right (1- (string-width (substring line 0 (match-end 0)))))
                             (lines (emacsvox-terminal--mc-box (emacsvox-terminal--list-slice rows (+ top 2) bottom) left right t)))
                   (emacsvox-terminal--mc-menu-item screen (+ top 2) left lines starts (cadr heading)))))
      (if (and open (not item)) '(:incomplete t)
        (emacsvox-terminal--mc-menu-choice (concat title " menu") item)))))

(defun emacsvox-terminal--mc-menu-result (before after operation)
  "Read the menu or item reached from BEFORE to AFTER by OPERATION."
  (let ((title (plist-get after :title)) (item (plist-get after :item)))
    (cond
     ((or (memq operation '(open review)) (not (eq (plist-get before :role) 'menu))
          (not (equal title (plist-get before :title))))
      (concat title (and item (concat ", " item))))
     ((not (equal item (plist-get before :item))) (or item title)))))

(provide 'emacsvox-terminal-midnight-commander-dialogue)
;;; emacsvox-terminal-midnight-commander-dialogue.el ends here
