;;; emacsvox-terminal-gnu-screen-display.el --- Read GNU Screen fields and highlights  -*- lexical-binding: t; -*-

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

;; Check for inverse text in visible cells before interpreting a caption,
;; prompt, list item or selection.  Match short prompts to the command.

;;; Code:

(require 'emacsvox-terminal-navigation)
(require 'emacsvox-terminal-output)

(defun emacsvox-terminal--gnu-screen-highlight (screen row from to)
  "Check the visible character range FROM to TO of ROW in SCREEN."
  (when-let* ((start (emacsvox-terminal--snapshot-row-start screen row))
              ((< from to)))
    (and (emacsvox-terminal--inverse-range-p screen (+ start from) (+ start to))
         (not (emacsvox-terminal--snapshot-range-concealed-p screen (+ start from) (+ start to))))))

(defun emacsvox-terminal--gnu-screen-message (raw)
  "Extract the highlighted notice ending at the cursor on RAW.
A short message leaves two spaces and the tail of an older caption."
  (when-let* ((row (plist-get raw :cursor-row))
              ((= row (1- (cdr (plist-get raw :size)))))
              (line (nth row (plist-get raw :rows)))
              (index (emacsvox-terminal--column-index line (plist-get raw :cursor-column)))
              ((emacsvox-terminal--gnu-screen-highlight raw row 0 index))
              ((or (= index (length line))
                   (not (emacsvox-terminal--gnu-screen-highlight raw row index (1+ index))))))
    (string-trim-right (substring line 0 index))))

(defconst emacsvox-terminal--gnu-screen-fields
  '((title "Set window's title to: " "Window title")
    (select "Switch to window: " "Switch to window")
    (command ":" "Screen command") (digraph "Enter digraph: " "Enter digraph")
    (windows "Search: " "Find window")
    (search-down "/" "Search forward") (search-up "?" "Search backward"))
  "Literal prompts in the last row of a region and their spoken headings.")

(defun emacsvox-terminal--gnu-screen-prompt (region command)
  "Recognise the prompt for COMMAND in the last application row of REGION."
  (when-let* ((y (plist-get region :cursor-row))
              ((= y (1- (cdr (plist-get region :size)))))
              (line (nth y (plist-get region :rows)))
              (index (emacsvox-terminal--column-index line (plist-get region :cursor-column)))
              (end (max index (length (string-trim-right line))))
              ((emacsvox-terminal--gnu-screen-highlight region y 0 end)))
    (let* ((text (substring line 0 end))
           (question (pcase (cons command text)
                       (`(kill . "Really kill this window [y/n]") "Kill this window? y for yes, n for no.")
                       (`(quit . "Really quit and kill all your windows [y/n]")
                        "Quit Screen and kill all windows? y for yes, n for no.")
                       (`(power . "D") "Power detach can log you out. Capital D to continue, n to cancel."))))
      (cond
       (question (list :kind 'confirm :target command :text question))
       ((and (eq command 'windows)
             (string-match (rx string-start "Really kill window " (group (+ digit)) " ("
                               (group (+ nonl)) ") [y/n]" string-end) text))
        (list :kind 'confirm :parent 'windows
              :text (format "Kill window %s, %s? y for yes, n for no."
                            (match-string 1 text) (match-string 2 text))))
       (t
        (when-let* ((kind (if (eq command 'copy)
                              (cond ((string-prefix-p "/" text) 'search-down)
                                    ((string-prefix-p "?" text) 'search-up))
                            command))
                    (spec (assq kind emacsvox-terminal--gnu-screen-fields))
                    (prefix (cadr spec)) (heading (nth 2 spec))
                    ((and (string-prefix-p prefix text) (<= (length prefix) index))))
          (let ((field (emacsvox-terminal--sanitize-output-row (substring text (length prefix)))))
            (list :kind (if (eq command 'windows) 'search kind)
                  :parent (and (memq command '(windows copy)) command)
                  :heading heading :field field :point (- index (length prefix))
                  :text (if (string-empty-p field) heading (concat heading ", " field))))))))))

(defun emacsvox-terminal--gnu-screen-field-label (kind event)
  "Name a submission of field KIND with EVENT."
  (when (memq event '(?\r return))
    (pcase kind
      ('command "Screen command") ('title "Title change") ('select "Window selection"))))

(provide 'emacsvox-terminal-gnu-screen-display)
;;; emacsvox-terminal-gnu-screen-display.el ends here
