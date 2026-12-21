;;; emacsvox-ses.el --- Speech-enable ses -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, ses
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
;; ses implements a simple spread sheet and is part of Emacs
;; This module speech-enables ses
;;; Code:

;;  required modules

;;; Code:
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-advice-editing)
(require 'cursor-sensor)
(require 'ses)

(defvar emacsvox--message-presenter)
(defvar ses--curcell)

(defvar ses--cells)
(defvar ses--named-cell-hashmap)
(defvar ses--numrows)
(defvar ses--numcols)

;;;  emacsvox ses accessors 

;; these additional accessors are defined in terms of the
;; earlier helpers by Emacsvox.
(defun emacsvox-ses-current-cell-symbol ()
  "Return symbol for current cell."
  (or 
   (get-text-property (point) 'cursor-intangible)
   (get-text-property (point) 'intangible)))

(defun emacsvox-ses-current-cell-value ()
  "Return current cell value."
  
  (ses-cell-value
   (car (ses-sym-rowcol (emacsvox-ses-current-cell-symbol)))
   (cdr (ses-sym-rowcol (emacsvox-ses-current-cell-symbol)))))

(defun emacsvox-ses-get-cell-value-by-name (cell-name)
  "Return current  value of cell specified by name."
  
  (ses-cell-value
   
   (car (ses-sym-rowcol cell-name))
   (cdr (ses-sym-rowcol cell-name))))

(defun emacsvox-ses--print-range (name)
  "Find NAME in the print area, excluding the space or newline between cells."
  (let ((coord (ses-sym-rowcol name)))
    (save-excursion
      (ses-goto-print (car coord) (cdr coord))
      (when (eq name (emacsvox-ses-current-cell-symbol))
        (cons (point) (1- (next-single-property-change
                           (point) 'cursor-intangible nil (point-max))))))))

(defun emacsvox-ses--marked-value-p (value)
  "Return non-nil if VALUE carries a speech mark SES removes on printing."
  (and (stringp value)
       (or (text-property-not-all 0 (length value) 'personality nil value)
           (emacsvox-aural--marked-string-p value))))

(defun emacsvox--advice-ses-print-cell-after (row col)
  "Restore speech marks in the printed cell at ROW and COL."
  (let ((value (ses-cell-value row col)))
    (when (emacsvox-ses--marked-value-p value)
      (when-let* ((range (emacsvox-ses--print-range (ses-cell-symbol row col))))
        (with-silent-modifications
          (emacsvox--mark-printed-value (car range) (cdr range) value))))))

(advice-add 'ses-print-cell :after #'emacsvox--advice-ses-print-cell-after)

(defun emacsvox--advice-ses-setup-after ()
  "Retain speech marks when SES rebuilds its read-only print area."
  (let ((pos (point-min)) name)
    (with-silent-modifications
      (while (setq name (get-text-property pos 'cursor-intangible))
        (let ((end (next-single-property-change pos 'cursor-intangible nil (point-max)))
              (value (symbol-value name)))
          (when (emacsvox-ses--marked-value-p value)
            (emacsvox--mark-printed-value pos (1- end) value))
          (setq pos end))))))

(advice-add 'ses-setup :after #'emacsvox--advice-ses-setup-after)

;;;  emacsvox ses summarizers 

(defun emacsvox-ses--value-text (name)
  "Read NAME's complete value with the printed cell's voices and marks."
  (let* ((value (format "%s" (emacsvox-ses-get-cell-value-by-name name)))
         (range (emacsvox-ses--print-range name)))
    (or (when range
          (let* ((printed (emacsvox-aural-source-substring (car range) (cdr range)))
                 (start (string-search value printed)))
            (cond
             (start (substring printed start (+ start (length value))))
             ;; A number or custom print format can change the spelling.
             ((emacsvox-aural--marked-string-p printed)
              (propertize value 'emacsvox-aural--password-source t)))))
        value)))

(defun emacsvox-ses--present (cell-name &optional icon)
  "Read CELL-NAME and its value with an optional ICON."
  (if (not (and (derived-mode-p 'ses-mode) (ses-is-cell-sym-p cell-name)))
      (message "No cell here")
    (let ((text (format "%s: %s" cell-name (emacsvox-ses--value-text cell-name))))
      (if icon
          (emacsvox-aural-submit
           text :module 'ses
           :occasion (if (eq icon 'task-done) 'state-change 'navigation)
           :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))
        (tts-speak text)))))

(defun emacsvox-ses-summarize-cell (cell-name)
  "Summarize specified  cell."
  (interactive
   (list
    (read-minibuffer "Cell: ")))
  (emacsvox-ses--present cell-name))

(defun emacsvox-ses-summarize-current-cell (&rest _ignore)
  "Summarize current cell."
  (interactive)
  (emacsvox-ses-summarize-cell
   (emacsvox-ses-current-cell-symbol)))

;;;  advice internals

;;;  new navigation commands 

(defun emacsvox-ses--move (rows columns)
  "Move by ROWS and COLUMNS in the print area and read the destination."
  (let* ((cell (emacsvox-ses-current-cell-symbol))
         (coordinates (or (ses-sym-rowcol cell) (user-error "No cell here")))
         (row (+ (car coordinates) rows))
         (column (+ (cdr coordinates) columns)))
    (unless (and (< -1 row ses--numrows) (< -1 column ses--numcols))
      (user-error "Edge of spreadsheet"))
    (ses-goto-print row column)
    (emacsvox-ses-summarize-current-cell)))

(defun emacsvox-ses-forward-column-and-summarize ()
  "Move to next column and summarize."
  (interactive)
  (emacsvox-ses--move 0 1))

(defun emacsvox-ses-backward-column-and-summarize ()
  "Move to previous column and summarize."
  (interactive)
  (emacsvox-ses--move 0 -1))

(defun emacsvox-ses-forward-row-and-summarize ()
  "Move to next row and summarize."
  (interactive)
  (emacsvox-ses--move 1 0))

(defun emacsvox-ses-backward-row-and-summarize ()
  "Move to previous row  and summarize."
  (interactive)
  (emacsvox-ses--move -1 0))

;;;  advice interactive commands

(defun emacsvox-ses-setup ()
  "Setup SES for use with emacsvox."
  
  )

(defun emacsvox--advice-ses-forward-or-insert-after (&optional count)
  "Read the cell that will receive the cursor after Tab."
  (when (and (ems-interactive-p 'ses-forward-or-insert)
             (> (or count 1) 0))
    (let* ((window (selected-window))
           ;; SES steps one character.  The cursor leaves the rest of
           ;; the cell just before redisplay, after post-command hooks.
           (destination
            (and cursor-intangible-mode (not cursor-sensor-inhibit)
                 (eq (window-buffer window) (current-buffer))
                 (integerp (window-parameter window 'cursor-intangible--last-point))
                 (cursor-sensor-tangible-pos (point) window))))
      (save-excursion
        (when destination (goto-char destination))
        (emacsvox-ses--present (emacsvox-ses-current-cell-symbol) 'large-movement)))))

(advice-add 'ses-forward-or-insert :after
            #'emacsvox--advice-ses-forward-or-insert-after)

(defun emacsvox--advice-ses-recalculate-cell-around (original &rest args)
  "Keep SES errors distinct from a successful calculation by ORIGINAL.
SES returns the result of `message' on a formula or printer error."
  (if (not (ems-interactive-p 'ses-recalculate-cell))
      (apply original args)
    (let* ((outer emacsvox--message-presenter)
           report sequence
           (result
            (let ((emacsvox--message-presenter
                   (lambda (arguments output)
                     (when (and (equal (car arguments) "%s") (stringp output))
                       (setq report output sequence emacsvox-aural--submission-sequence))
                     (and outer (funcall outer arguments output)))))
              (apply original args))))
      ;; A formula can print a message of its own.  A successful single
      ;; calculation returns the cell value, including string values.
      (if (and report (eq result report)
               (not (and (symbolp ses--curcell) (eq (symbol-value ses--curcell) result))))
          (when (= sequence emacsvox-aural--submission-sequence)
            (tts-speak report))
        (emacsvox-ses--present (emacsvox-ses-current-cell-symbol) 'task-done))
      result)))

(advice-add 'ses-recalculate-cell :around
            #'emacsvox--advice-ses-recalculate-cell-around)

(defun emacsvox--advice-ses-jump-after (&rest _)
  "Read the destination after an interactive jump."
  (when (ems-interactive-p 'ses-jump)
    (emacsvox-ses--present (emacsvox-ses-current-cell-symbol) 'large-movement)))

(advice-add 'ses-jump :after #'emacsvox--advice-ses-jump-after)

;;;  Setup:

(emacsvox-ses-setup)

(provide 'emacsvox-ses)

;;; emacsvox-ses.el ends here
