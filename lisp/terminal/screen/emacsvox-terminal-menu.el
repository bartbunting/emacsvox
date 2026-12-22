;;; emacsvox-terminal-menu.el --- Rendered questions and menu choices  -*- lexical-binding: t; -*-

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

;; Recognise Survey and Expo prompts from the displayed rows.  Compare
;; the two selections before reporting a choice reached with an arrow.

;;; Code:

(require 'emacsvox-terminal-focus)

(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--menu-choices (rows row cursor-row width expo)
  "Read choices from ROWS at ROW and verify CURSOR-ROW for this menu.
Expo parks the cursor below the list.  Survey puts it on the selected row."
  (let ((prefix (if expo
                    (rx string-start (group (any "❯ ")) "   " (group (+ not-newline)))
                  (rx string-start (group (any "> ")) " " (group (+ not-newline)))))
        choices index selected-row ambiguous)
    (while (and rows (not (string-blank-p (car rows)))
                (string-match prefix (car rows)))
      (let* ((selected (not (equal (match-string 1 (car rows)) " ")))
             (label (match-string 2 (car rows)))
             (line (pop rows)))
        (when selected
          (setq ambiguous (numberp index) index (length choices) selected-row row))
        (cl-incf row)
        ;; Descriptions and labels in the Expo list can wrap over several rows.
        (while (and expo width (= (string-width line) width)
                    (car rows) (not (string-blank-p (car rows)))
                    (not (string-match-p prefix (car rows))))
          (setq line (pop rows) label (concat label line))
          (cl-incf row))
        (push (string-trim label) choices)))
    (when (and index (not ambiguous) (cdr choices)
               (if expo
                   (and (equal cursor-row row) (car rows) (string-blank-p (car rows)))
                 (or (null cursor-row) (= cursor-row selected-row))))
      (list :choices (nreverse choices) :index index :row selected-row :expo expo))))

(defun emacsvox-terminal--question-menu (rows &optional cursor-row width)
  "Recognize a Survey or Expo arrow-choice question in ROWS at CURSOR-ROW.
Use WIDTH to join wrapped rows.  Require the navigation hint and one marker."
  (let ((row 0) menu)
    (while (and rows (not menu))
      (when (string-prefix-p "? " (car rows))
        (let* ((tail rows)
               (line (pop tail))
               (heading line)
               (start (1+ row))
               (hint (rx string-start "? " (group (+? not-newline))
                         (or "  [Use arrows to move, type to filter]"
                             (group " › - Use arrow-keys. Return to submit." (* blank) string-end)))))
          (while (and (not (string-match hint heading))
                      width (= (string-width line) width) tail)
            (setq line (pop tail) heading (concat heading line))
            (cl-incf start))
          (when (string-match hint heading)
            (let ((question (match-string 1 heading))
                  (expo (not (null (match-beginning 2)))))
              (when-let* ((choices (emacsvox-terminal--menu-choices
                                    tail start cursor-row width expo)))
                (setq menu (append choices (list :question question :question-row row))))))))
      (setq rows (cdr rows) row (1+ row)))
    menu))

(defun emacsvox-terminal--question-menu-feedback (diff snapshot &optional earlier)
  "Return feedback for a menu change in DIFF and SNAPSHOT.
EARLIER counts rows that began before foreground speech resumed.
Return `earlier-menu' to suppress an entry whose selection was already
visible before automatic speech resumed.  Arrows still read the new choice."
  (when (and (not (plist-get snapshot :alternate-screen))
             (not (plist-get diff :alternate-screen-changed)))
    (when-let* ((menu (emacsvox-terminal--question-menu
                      (plist-get snapshot :rows)
                      (plist-get snapshot :cursor-row)
                      (car (plist-get snapshot :size))))
                (label (nth (plist-get menu :index) (plist-get menu :choices)))
                (choice (emacsvox-terminal--bounded-focus-text
                         (if (and (plist-get menu :expo) (string-match " - " label))
                             (substring label 0 (match-beginning 0))
                           label))))
      (let ((old (emacsvox-terminal--question-menu
                  (plist-get diff :old-rows) (plist-get diff :old-cursor-row)
                  (car (plist-get snapshot :size))))
            (navigation (plist-get diff :navigation)))
        (cond
         ((not (equal (plist-get old :question) (plist-get menu :question)))
          (unless (plist-get diff :size-changed)
            (cond
             ((< (plist-get menu :row) (or earlier 0)) 'earlier-menu)
             ((< (plist-get menu :question-row) (or earlier 0)) choice)
             (t (concat (emacsvox-terminal--bounded-focus-text (plist-get menu :question))
                        " " choice)))))
         ;; Expo may resize while redrawing. The same question and choices
         ;; with a new marker still identify the destination of the arrow.
         ((and (or (not (plist-get diff :size-changed)) (plist-get menu :expo))
               (equal (plist-get old :choices) (plist-get menu :choices))
               (/= (plist-get old :index) (plist-get menu :index))
               (not (plist-get navigation :ambiguous))
               (memq (plist-get navigation :direction) '(up down)))
          choice))))))

(defun emacsvox-terminal--question-input-feedback (diff snapshot)
  "Return a new rendered question prompt at the cursor after a menu redraw.
Read only an unanswered question ending in a colon, never input after it."
  (when (and (not (plist-get snapshot :alternate-screen))
             (not (plist-get diff :size-changed))
             (not (plist-get diff :alternate-screen-changed)))
    (when-let* ((row (plist-get snapshot :cursor-row))
                (text (nth row (plist-get snapshot :rows)))
                (prompt (string-trim-right text))
                ((not (seq-some
                       (lambda (old) (equal prompt (string-trim-right old)))
                       (plist-get diff :old-rows))))
                ((string-match "\\`? \\([^:]+:\\)\\'" prompt)))
      (emacsvox-terminal--bounded-focus-text (match-string 1 prompt)))))

(provide 'emacsvox-terminal-menu)
;;; emacsvox-terminal-menu.el ends here
