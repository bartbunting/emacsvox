;;; emacsvox-table-speech.el --- Spoken table content  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop tables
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

;; Format selected cells, rows, columns and coordinates for reading
;; and settings previews.  Capture live source properties only for the
;; values being spoken.  Copy commands retain the original cell contents.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-planner)
(require 'emacsvox-table-cells)
(require 'emacsvox-table-preferences)

(defun emacsvox-table-reader--format (cell presentation &optional movement)
  "Format CELL as PRESENTATION using effective preferences.
MOVEMENT enables optional coordinate and repeated-title feedback."
  (let* ((emacsvox-table-reader-titles (emacsvox-table-reader--preference 'titles))
         (emacsvox-table-reader-data-position (emacsvox-table-reader--preference 'data-position))
         (titles (list (plist-get cell :row-title) (plist-get cell :column-title))))
    (when (and movement (eq presentation 'cell)
               (not (emacsvox-table-reader--preference 'repeat-titles)))
      (when (equal (car titles) (car emacsvox-table-reader--last-titles))
        (setq emacsvox-table-reader-titles (remq 'row emacsvox-table-reader-titles)))
      (when (equal (cadr titles) (cadr emacsvox-table-reader--last-titles))
        (setq emacsvox-table-reader-titles (remq 'column emacsvox-table-reader-titles))))
    (let ((text (funcall
                 (pcase presentation
                   ('cell #'emacsvox-table-reader--cell-speech)
                   ('row #'emacsvox-table-reader--row-speech)
                   ('column #'emacsvox-table-reader--column-speech)
                   ('context #'emacsvox-table-reader--context-speech)
                   ('dimensions #'emacsvox-table-reader--dimensions-speech)) cell)))
      (when movement (setq emacsvox-table-reader--last-titles titles))
      (if (and movement (emacsvox-table-reader--preference 'coordinates))
          (concat text " " (emacsvox-table-reader--context-speech cell))
        text))))

(defun emacsvox-table-reader--title-face (title face)
  "Give TITLE its reader FACE without overriding explicit voices or muting."
  ;; The planner prefers captured faces over the string's face property.
  ;; Give the reader face the same priority in that snapshot.
  (let ((start 0))
    (while (< start (length title))
      (let* ((end (next-property-change start title (length title)))
             (faces (get-text-property start emacsvox-aural-source-faces-property title)))
        (when (and faces (not (get-text-property start 'personality title))
                   (not (emacsvox-aural-voice-inaudible-p
                         (emacsvox-aural--string-style title start faces))))
          (put-text-property
           start end emacsvox-aural-source-faces-property
           (emacsvox-aural--normalize-source-face-records
            (append (emacsvox-aural--source-face-records face 'text-property 'face) faces))
           title))
        (setq start end))))
  title)

(defun emacsvox-table-reader--title (title face data)
  "Return TITLE voiced with FACE unless it is blank or duplicates DATA."
  (when-let* ((title (and title (string-trim title)))
              ((not (string-empty-p title)))
              ((not (string= (substring-no-properties title)
                             (substring-no-properties data)))))
    (setq title (copy-sequence title))
    (add-face-text-property 0 (length title) face t title)
    title))

(defun emacsvox-table-reader--empty-cell-text (default)
  "Use the configured phrase, falling back to the reader's DEFAULT."
  (let ((phrase emacsvox-table-reader-empty-cell-phrase))
    (if (and (stringp phrase) (not (string-blank-p phrase)))
        (string-trim phrase)
      default)))

(defun emacsvox-table-reader--spoken-value (cell row column value &optional face)
  "Read VALUE at ROW and COLUMN in CELL, using FACE for a title.
Overlays can change without invalidating the plain source index.
Capture just the cells being read, including those in the table browser."
  (let* ((capture (plist-get cell :source-value))
         (clean (plist-get cell :source-clean))
         (span (and clean (nth column (aref (plist-get cell :source-spans) row)))))
    (if (or capture span)
        (save-match-data
          ;; Expand masks before a string of stars can become emphasis.
          (let* ((source
                  (if capture (funcall capture cell row column value 'speak)
                    (let ((start (max (point-min) (car span)))
                          (end (min (point-max) (cdr span))))
                      (if (< start end) (emacsvox-aural-source-substring start end) ""))))
                 (words (string-trim (emacsvox-aural--describe-passwords source t)))
                 (text (emacsvox-aural--describe-folds
                        (if clean (funcall clean words) words))))
            (if face (emacsvox-table-reader--title-face text face) text)))
      value)))

(defun emacsvox-table-reader--spoken-heading (cell column title)
  "Read TITLE for COLUMN in CELL from the heading's own source.
Only tables with a header row store headings in the first row."
  (if (plist-get cell :column-titles)
      title
    (emacsvox-table-reader--spoken-value cell 0 column title 'bold)))

(defun emacsvox-table-reader--sentence (parts)
  "Join PARTS without saying punctuation around sound-only values."
  (let* ((spoken (seq-remove (lambda (part)
                               (eq 'cue-only (get-text-property 0 'emacsvox-aural--folded part)))
                             parts))
         (text (if spoken (concat (string-join spoken ", ") ".") (copy-sequence " "))))
    (unless (= (length parts) (length spoken))
      ;; Keep the cue on the sentence even if all the values were omitted.
      (put-text-property 0 1 'emacsvox-aural--folded t text))
    text))

(defun emacsvox-table-reader--cell-speech (cell)
  "Format semantic table CELL according to the table speech options."
  (let* ((row (plist-get cell :row-index))
         (column (plist-get cell :column-index))
         (raw-data (emacsvox-table-reader--spoken-value
                    cell row column (plist-get cell :data)))
         (data (string-trim (or raw-data "")))
         (data (if (string-empty-p data)
                   (emacsvox-table-reader--empty-cell-text "blank")
                 data))
         (row-title
          (when-let* (((memq 'row emacsvox-table-reader-titles))
                      (title (plist-get cell :row-title)))
            (emacsvox-table-reader--title
             (emacsvox-table-reader--spoken-value cell row 0 title 'italic) 'italic data)))
         (column-title
          (when-let* (((memq 'column emacsvox-table-reader-titles))
                      (title (plist-get cell :column-title)))
            (emacsvox-table-reader--title
             (emacsvox-table-reader--spoken-heading cell column title) 'bold data)))
         (titles (delq nil (list row-title column-title)))
         (parts (if (eq emacsvox-table-reader-data-position 'first)
                    (cons data titles)
                  (append titles (list data)))))
    (emacsvox-table-reader--sentence parts)))

(defun emacsvox-table-reader--context-speech (cell)
  "Format the position and dimensions of semantic table CELL."
  (let ((row-index (plist-get cell :row-index))
        (row-count (plist-get cell :row-count))
        (column (1+ (plist-get cell :column-index)))
        (column-count (plist-get cell :column-count)))
    (cond
     ((and (plist-get cell :column-titles-p) (zerop row-index))
      (let ((data-rows (1- row-count)))
        (format "Header row, column %d of %d; table has %d data %s."
                column column-count data-rows
                (if (= data-rows 1) "row" "rows"))))
     ((plist-get cell :column-titles-p)
      (format "Data row %d of %d, column %d of %d."
              row-index (1- row-count) column column-count))
     (t
      (format "Row %d of %d, column %d of %d."
              (1+ row-index) row-count column column-count)))))

(defun emacsvox-table-reader--dimensions-speech (cell)
  "Format the dimensions of the table containing semantic CELL."
  (let* ((column-titles-p (plist-get cell :column-titles-p))
         (rows (- (plist-get cell :row-count)
                  (if column-titles-p 1 0)))
         (columns (plist-get cell :column-count)))
    (format "Table, %d %s, %d %s."
            rows
            (if column-titles-p
                (if (= rows 1) "data row" "data rows")
              (if (= rows 1) "row" "rows"))
            columns
            (if (= columns 1) "column" "columns"))))

(defun emacsvox-table-reader--leading-title-speech (title face)
  "Format leading table TITLE with FACE, or return nil when it is blank."
  (when-let* ((title (emacsvox-table-reader--title title face "")))
    (emacsvox-table-reader--sentence (list title))))

(defun emacsvox-table-reader--row-speech (cell)
  "Format the logical table row containing semantic CELL."
  (let* ((rows (plist-get cell :rows))
         (row-index (plist-get cell :row-index))
         (row (nth row-index rows))
         (column-titles-p (plist-get cell :column-titles-p))
         (header-row-p (and column-titles-p (zerop row-index)))
         (row-title
          (when (and (not header-row-p)
                     (memq 'row emacsvox-table-reader-titles))
            (emacsvox-table-reader--leading-title-speech
             (emacsvox-table-reader--spoken-value cell row-index 0 (car row) 'italic) 'italic)))
         (first-column (if row-title 1 0))
         entries)
    (when header-row-p
      (push "Header row." entries))
    (when row-title
      (push row-title entries))
    (cl-loop
     for data in (nthcdr first-column row)
     for column from first-column
     do
     (push
      (emacsvox-table-reader--cell-speech
       (list :data (emacsvox-table-reader--spoken-value cell row-index column data)
             :column-title
             (when-let* (((memq 'column emacsvox-table-reader-titles))
                         (title (nth column (emacsvox-table-reader--column-titles cell))))
               (emacsvox-table-reader--spoken-heading cell column title))))
      entries))
    (string-join (nreverse entries) " ")))

(defun emacsvox-table-reader--column-speech (cell)
  "Format the logical table column containing semantic CELL."
  (let* ((rows (plist-get cell :rows))
         (column (plist-get cell :column-index))
         (column-titles-p (plist-get cell :column-titles-p))
         (column-title
          (when-let* (((memq 'column emacsvox-table-reader-titles))
                      (headings (emacsvox-table-reader--column-titles cell)))
            (emacsvox-table-reader--leading-title-speech
             (emacsvox-table-reader--spoken-heading cell column (nth column headings))
             'bold)))
         (data-rows (if column-titles-p (cdr rows) rows))
         entries)
    (when column-title
      (push column-title entries))
    (cl-loop for row in data-rows
             for index from (if column-titles-p 1 0)
             do (push
                 (emacsvox-table-reader--cell-speech
                  (list :data (emacsvox-table-reader--spoken-value
                               cell index column (nth column row))
                        :row-title
                        (when (memq 'row emacsvox-table-reader-titles)
                          (emacsvox-table-reader--spoken-value cell index 0 (car row) 'italic))))
                 entries))
    (string-join (nreverse entries) " ")))

(defun emacsvox-table-reader--settings-speech (titles data-position)
  "Summarise selected TITLES and DATA-POSITION after a change."
  (format "Table speech: %s; column titles %s; row titles %s."
          (if (eq data-position 'first) "data first" "titles first")
          (if (memq 'column titles) "on" "off")
          (if (memq 'row titles) "on" "off")))

(provide 'emacsvox-table-speech)
;;; emacsvox-table-speech.el ends here
