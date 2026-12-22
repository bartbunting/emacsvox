;;; emacsvox-terminal-nano-display.el --- Recognise visible GNU nano screens  -*- lexical-binding: t; -*-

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

;; Read the title, document, prompt and shortcut rows within the active
;; terminal area.  A narrow title can lose the version and a wide display
;; can hide the shortcuts.  Automatic detection needs independent clues.
;; Explicit review also works from a retained snapshot.

;;; Code:

(require 'emacsvox-terminal-editor-text)
(require 'emacsvox-terminal-area)
(require 'emacsvox-terminal-focus)
(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--nano-brand
  (rx string-start (* blank) "GNU nano" (+ blank) (+ digit) "." (+ digit)
      (* (or digit ".")) (or (+ blank) string-end)))

(defun emacsvox-terminal--nano-title (line)
  "Extract the visible file or buffer name from the title LINE."
  (let ((name (string-trim (replace-regexp-in-string emacsvox-terminal--nano-brand "" line))))
    (setq name (string-remove-prefix "File: " name))
    (unless (string-blank-p name)
      (string-trim-right name (rx (+ blank) (or "Modified" "View" "*"))))))

(defun emacsvox-terminal--nano-shortcuts (first last)
  "Recognise two shortcut rows FIRST and LAST and the control they describe."
  (cond
   ((and (string-match-p (rx string-start (* blank) "Y" (+ blank) "Yes") first)
         (string-match-p (rx string-start (* blank) "N" (+ blank) "No") last))
    'choices)
   ((and (string-match-p (rx string-start (or "^G" "^H") (+ blank)) first)
         (string-match-p (rx string-start (or "^X" "^Q") (+ blank)) last))
    'document)
   ((and (string-prefix-p "^L " first)
         (string-match-p (rx string-start (or "^X" "^Q") (+ blank) "Close") last))
    'help)
   ((and (string-prefix-p "^" first) (string-prefix-p "^C " last)) 'prompt)))

(defun emacsvox-terminal--nano-header-p (screen top title)
  "Check the styling at the start of the TITLE on row TOP of SCREEN."
  (when-let* ((offset (emacsvox-terminal--snapshot-row-start screen top))
              (index (string-match (rx (not blank)) title))
              (pos (+ offset index)))
    (cl-loop for (start end style) in (plist-get screen :styles) while (<= start pos)
             thereis (and (< pos end)
                          (or (emacsvox-terminal--highlight-signature style)
                              (memq 'bold (plist-get style :traits)))))))

(defun emacsvox-terminal--nano-layout (screen &optional discover)
  "Locate nano on SCREEN.  DISCOVER requires evidence for automatic entry.
Once selected, accept a styled file name even with both the version and
the two shortcut rows hidden.  The status row is outside the document."
  (when-let* (((plist-get screen :size))
              (rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              ((natnump (plist-get screen :cursor-column)))
              (area (emacsvox-terminal--application-area screen))
              (top (plist-get area :top)) (end (plist-get area :bottom))
              ((<= (+ top 3) end))
              (title (nth top rows))
              (first (or (nth (- end 2) rows) "")) (last (or (nth (1- end) rows) "")))
    (let* ((case-fold-search nil)
           (brand (string-match-p emacsvox-terminal--nano-brand title))
           (shortcuts (emacsvox-terminal--nano-shortcuts first last))
           (footer (- end (if shortcuts 3 1)))
           (help (and (eq shortcuts 'help)
                      (or (not discover) (string-match-p (rx "nano" (+ blank) "help") title)))))
      (when (and (< top row) (<= row footer)
                 ;; Screen can leave the old title above the restored shell.
                 (or shortcuts (< row footer)
                     (and (string-match-p (rx (or ": " (seq "?" (* blank) string-end))) last)
                          (emacsvox-terminal--nano-header-p screen footer last)))
                 (or (not discover) (emacsvox-terminal--visible-cursor-p screen)
                     help (eq shortcuts 'choices))
                 (or (and brand shortcuts)
                     help
                     (and (or brand (not discover)
                              (and (eq shortcuts 'document)
                                   (string-match-p (rx "Help" (+ blank) (or "^O" "^W") " Write") first)
                                   (string-match-p (rx "Exit" (+ blank) (or "^R" "^O") " Read") last)))
                          (emacsvox-terminal--nano-header-p screen top title))))
        (list :top (1+ top) :end footer :name (emacsvox-terminal--nano-title title)
              :shortcuts shortcuts :modern (and (eq shortcuts 'document) (string-prefix-p "^Q " last))
              :help help)))))

(defun emacsvox-terminal--nano-display-p (screen)
  "Whether SCREEN identifies a nano document or control."
  (and (emacsvox-terminal--nano-layout screen t) t))

(defun emacsvox-terminal--nano-number-prefix (screen row line)
  "Return (NUMBER . WIDTH) for a styled number before LINE on ROW of SCREEN."
  (when-let* (((string-match (rx string-start (* blank) (group (+ digit)) (or " " string-end)) line))
              (end (match-end 1)) (number (string-to-number (match-string 1 line)))
              (start (emacsvox-terminal--snapshot-row-start screen row))
              ((emacsvox-terminal--inverse-range-p screen start (+ start end)))
              ((not (emacsvox-terminal--inverse-range-p screen (+ start end) (+ start end 1)))))
    (cons number (1+ end))))

(defun emacsvox-terminal--nano-number (screen row line)
  "Identify a numbered margin on ROW of SCREEN before the text of LINE.
A highlighted number can itself be a match.  An unpadded number
needs a neighbouring line number in the same column."
  (when-let* ((number (emacsvox-terminal--nano-number-prefix screen row line)))
    (when (or (string-prefix-p " " line)
              (cl-loop for step in '(-1 1)
                       for n = (+ row step)
                       for other = (and (>= n 0) (nth n (plist-get screen :rows)))
                       thereis (and other (equal (cons (+ (car number) step) (cdr number))
                                                 (emacsvox-terminal--nano-number-prefix screen n other)))))
      number)))

(defun emacsvox-terminal--nano-question (message first last)
  "Read MESSAGE with only the answers visible on FIRST and LAST."
  (concat (string-trim message) " Y Yes, "
          (when (string-match-p (rx "A" (+ blank) "All") first) "A All, ")
          "N No" (when (string-match-p (rx "^C" (+ blank) "Cancel") last) ", Control C Cancel")))

(defun emacsvox-terminal--nano-replacement (screen layout)
  "Describe a single highlighted replacement in SCREEN inside LAYOUT.
Use a visible file number when available.  Otherwise give the screen
row, so two occurrences on identical lines remain distinguishable."
  (let ((rows (plist-get screen :rows)))
    (when-let* ((hit (emacsvox-terminal--unique-highlight
                      screen (plist-get layout :top) (plist-get layout :end)
                      (lambda (region)
                        (let ((row (plist-get region :row-start)))
                          (or (> (plist-get region :column-start) 0)
                              (not (emacsvox-terminal--nano-number screen row (nth row rows))))))))
                (row (plist-get hit :row-start)) (line (nth row rows)))
      (let* ((number (emacsvox-terminal--nano-number screen row line))
             (margin (or (cdr number) 0))
             (column (- (plist-get hit :column-start) margin)))
        (when (and (>= column 0) (<= margin (length line)))
          (format "%s %d, column %d. %s"
                  (if number "Line" "Row") (or (car number) (1+ row)) (1+ column)
                  (emacsvox-terminal--editor-row-text (substring line margin))))))))

(defun emacsvox-terminal--nano-view (screen)
  "Return the editable position or control visible in SCREEN."
  (when-let* ((layout (emacsvox-terminal--nano-layout screen))
              (rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              (end (plist-get layout :end))
              (line (nth row rows)) (footer (or (nth end rows) "")))
    (let* ((shortcuts (plist-get layout :shortcuts))
           (message (string-trim footer))
           (status (when (and (string-prefix-p "[" message) (string-suffix-p "]" message))
                     (string-trim (substring message 1 -1))))
           (number (and (< row end) (not (plist-get layout :help))
                        (emacsvox-terminal--nano-number screen row line)))
           (label (and (= row end) (not status)
                       (string-match (rx string-start (+? nonl) ": ") line)
                       (match-string 0 line)))
           (kind (cond ((plist-get layout :help) 'help)
                       ((eq shortcuts 'choices) 'question)
                       ((and (= row end) (string-suffix-p "?" message) (not label)) 'question)
                       (label 'field)
                       ((< row end) 'document)))
           (target (and (eq kind 'question) (string-prefix-p "Replace " message)
                        (emacsvox-terminal--nano-replacement screen layout)))
           (question (cond ((eq shortcuts 'choices)
                            (emacsvox-terminal--nano-question message (nth (1+ end) rows) (nth (+ 2 end) rows)))
                           ((memq kind '(question field)) message)))
           (point (when (memq kind '(field document))
                    (emacsvox-terminal--editor-point screen nil line
                                                     (if label (string-width label) (cdr number))))))
      ;; Erasing a field can leave terminal padding up to the right edge.
      ;; Keep spaces that the cursor has actually passed.
      (when (and point label)
        (let ((value (plist-get point :line)))
          (setf (plist-get point :line)
                (substring value 0 (max (plist-get point :index)
                                        (length (string-trim-right value)))))))
      (when kind
        (append (list :kind kind :point point :number (car number) :target target
                      :question (if target (concat target ". " question) question)
                      :field label :status status)
                layout)))))

(defun emacsvox-terminal--nano-entry-prompt (screen)
  "Return a question or an input field if nano opens one on SCREEN."
  (plist-get (emacsvox-terminal--nano-view screen) :question))

(defun emacsvox-terminal--nano-opening (screen)
  "Name the visible file and current line when nano opens on SCREEN."
  (when-let* ((view (emacsvox-terminal--nano-view screen)))
    (if (plist-get view :help) "Help"
      (string-join (delq nil (list (plist-get view :name)
                                   (when-let* ((point (plist-get view :point)))
                                     (emacsvox-terminal--editor-row-text (plist-get point :line)))))
                   ". "))))

(defun emacsvox-terminal--nano-cursor-line (screen)
  "Return the current text or prompt on SCREEN, without a number margin."
  (let ((view (emacsvox-terminal--nano-view screen)))
    (or (plist-get view :question) (plist-get (plist-get view :point) :line)
        (nth (plist-get screen :cursor-row) (plist-get screen :rows)))))

(defun emacsvox-terminal--nano-describe (_context screen)
  "Review the visible prompt, document or help text on SCREEN."
  (when-let* ((view (emacsvox-terminal--nano-view screen)))
    (if-let* ((question (plist-get view :question)))
        (list :text question)
      (let ((rows (emacsvox-terminal--list-slice (plist-get screen :rows)
                                             (plist-get view :top) (plist-get view :end))))
        (list :rows (reverse (seq-drop-while #'string-blank-p (reverse rows))))))))

(provide 'emacsvox-terminal-nano-display)
;;; emacsvox-terminal-nano-display.el ends here
