;;; emacsvox-eat-mc-dialogue.el --- Read Midnight Commander controls in EAT  -*- lexical-binding: t; -*-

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

(require 'emacsvox-eat-screen)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-eat--mc-box (rows left right)
  "Read a closed box from ROWS between columns LEFT and RIGHT inclusive.
Start below the top border. Preserve the width and position of each
interior line so the cursor can distinguish neighbouring controls."
  (let (lines)
    (cl-loop for row in rows
             for line = (emacsvox-eat--column-slice row left (1+ right))
             unless (and line (= (string-width line) (1+ (- right left)))) return nil
             when (string-match-p (rx string-start (any "└+") (+ (any "─-")) (any "┘+") string-end) line)
             return (nreverse lines)
             unless (and (memq (aref line 0) '(?│ ?├ ?|))
                         (memq (aref line (1- (length line))) '(?│ ?┤ ?|))) return nil
             do (push (substring line 1 -1) lines))))

(defconst emacsvox-eat--mc-flag
  (rx (or (seq "[" (any " xX") "]") (seq "(" (any " *") ")")) (+ blank))
  "A checkbox or radio button before its label.")

(defun emacsvox-eat--mc-option (line point)
  "Describe the option at POINT in LINE, including its current state."
  (when-let* (((> point 0))
              ((string-match emacsvox-eat--mc-flag line (1- point)))
              ((= (match-beginning 0) (1- point)))
              (start (match-end 0))
              (label (string-trim (substring line start (string-match emacsvox-eat--mc-flag line start))))
              ((not (string-empty-p label))))
    (let ((radio (eq (aref line (1- point)) ?\())
          (off (eq (aref line point) ?\s)))
      (concat label ", " (if radio (if off "unselected" "selected") (if off "unchecked" "checked"))))))

(defun emacsvox-eat--mc-button (line point)
  "Find a button enclosing POINT in LINE."
  (let ((pos 0) name)
    (while (and (not name)
                (string-match (rx "[" (? "<") (+ blank) (group (+? (not (any "[]"))))
                                  (+ blank) (? ">") "]") line pos))
      (setq pos (match-end 0))
      (when (<= (match-beginning 0) point (1- pos))
        (setq name (concat (string-trim (match-string 1 line)) " button"))))
    name))

(defun emacsvox-eat--mc-input (line point label)
  "Read the visible field in LINE at POINT with the preceding LABEL."
  (when (and label (string-suffix-p ":" label) (>= point 1) (string-prefix-p " " line))
    (let* ((text (string-remove-suffix "[^]" (string-trim-right (substring line 1))))
           (pos (1- point))
           (value (if (> pos (length text)) (substring line 1 point) text)))
      (list :heading label :field value :point pos :replace-field t
            :item (concat label " " (if (string-empty-p value) "blank" value))))))

(defun emacsvox-eat--mc-question (title lines stop)
  "Read TITLE and the question in LINES before STOP or the first rule."
  (let* ((words (cl-loop for line in lines for i below stop
                         for text = (string-trim line)
                         until (string-match-p (rx string-start (+ (any "─-")) string-end) text)
                         unless (or (string-empty-p text) (string-match-p emacsvox-eat--mc-flag text))
                         collect text))
         (question (string-join words " ")))
    (cond
     ((string-empty-p question) title)
     ((string-prefix-p title question t) question)
     (t (concat title ". " question)))))

(defun emacsvox-eat--mc-focus (title lines row column)
  "Read TITLE and the control at relative ROW and COLUMN inside LINES."
  (when-let* ((line (nth row lines))
              (point (emacsvox-eat--column-index line column))
              (label (and (> row 0) (string-trim (nth (1- row) lines)))))
    (when-let* ((control (if-let* ((item (or (emacsvox-eat--mc-option line point) (emacsvox-eat--mc-button line point))))
                             (list :item item)
                           (emacsvox-eat--mc-input line point label))))
      (let* ((field (plist-get control :heading))
             (question (emacsvox-eat--mc-question title lines (if field (1- row) row))))
        (append (list :role 'dialogue :title title :question question
                      :selection-id (list 'dialogue title row (or field (plist-get control :item))))
                control)))))

(defun emacsvox-eat--mc-dialogue (screen top bottom)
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
                         ((< left x right))
                         (lines (emacsvox-eat--mc-box (emacsvox-eat--list-slice rows (1+ i) bottom) left right)))
               (or (emacsvox-eat--mc-focus title lines (- y i 1) (- x left 1))
                   '(:incomplete t))))))

(defun emacsvox-eat--mc-dialogue-result (before after operation)
  "Read the question on entry, then follow focus from BEFORE to AFTER for OPERATION."
  (cond
   ((or (memq operation '(open review))
        (not (eq (plist-get before :role) 'dialogue))
        (not (equal (plist-get before :title) (plist-get after :title))))
    (concat (plist-get after :question) "\n" (plist-get after :item)))
   ((not (equal (plist-get before :selection-id) (plist-get after :selection-id)))
    (plist-get after :item))))

(defun emacsvox-eat--mc-menu-heading (bar offset runs)
  "Find the one highlighted heading on BAR at OFFSET in RUNS.
Skip the initial letter. Its shortcut can have a different colour."
  (let ((pos 0) (plain (emacsvox-eat--range-highlight runs offset (1+ offset))) found)
    (while (string-match (rx (+ alpha)) bar pos)
      (setq pos (match-end 0))
      (let* ((end (+ offset pos))
             (style (emacsvox-eat--range-highlight runs (1- end) end)))
        (when (and style (not (equal style plain)))
          (push (list (match-string 0 bar) style) found))))
    (and (length= found 1) (car found))))

(defun emacsvox-eat--mc-menu-item (rows first left right starts runs style)
  "Find one item matching STYLE inside a menu in ROWS.
FIRST is the row below the top border. LEFT and RIGHT are the border
columns. Use STARTS and RUNS from the same screen as ROWS."
  (let ((lines (emacsvox-eat--mc-box rows left right)) found)
    (cl-loop for line in lines for row in rows for y from first
             for start = (+ (aref starts y) (emacsvox-eat--column-index row (1+ left)))
             for end = (+ start (length line))
             when (and (equal style (emacsvox-eat--range-highlight runs start (1+ start)))
                       (equal style (emacsvox-eat--range-highlight runs (1- end) end))
                       (not (string-blank-p line)))
             do (push (string-join (split-string (string-trim line) (rx (>= 2 blank))) ", ") found))
    (and (length= found 1) (car found))))

(defun emacsvox-eat--mc-menu (screen top bottom starts)
  "Use row STARTS to find a menu between TOP and BOTTOM of panel SCREEN."
  (when-let* ((runs (plist-get screen :styles))
              (rows (plist-get screen :rows))
              (heading (emacsvox-eat--mc-menu-heading (nth top rows) (aref starts top) runs)))
    (let* ((title (car heading)) (line (nth (1+ top) rows))
           (open (string-match (rx (any "┌+") (+ (any "─-")) (any "┐+")) line))
           (item (and open
                      (emacsvox-eat--mc-menu-item (emacsvox-eat--list-slice rows (+ top 2) bottom)
                                    (+ top 2) (string-width (substring line 0 open))
                                    (1- (string-width (substring line 0 (match-end 0))))
                                    starts runs (cadr heading)))))
      (if (and open (not item)) '(:incomplete t)
        (list :role 'menu :title title :item item :selection-id (list 'menu title item))))))

(defun emacsvox-eat--mc-menu-result (before after operation)
  "Read the current menu on entry, then the item reached in AFTER from BEFORE by OPERATION."
  (let ((title (plist-get after :title)) (item (plist-get after :item)))
    (cond
     ((or (memq operation '(open review)) (not (eq (plist-get before :role) 'menu))
          (not (equal title (plist-get before :title))))
      (concat title " menu" (and item (concat ", " item))))
     ((not (equal item (plist-get before :item))) (or item (concat title " menu"))))))

(provide 'emacsvox-eat-mc-dialogue)
;;; emacsvox-eat-mc-dialogue.el ends here
