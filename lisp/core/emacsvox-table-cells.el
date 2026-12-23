;;; emacsvox-table-cells.el --- Logical table cells and navigation  -*- lexical-binding: t; -*-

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

;; Choose a logical cell and a movement destination from an adapter's
;; indexed rows.  Adapters keep their own rules for mapping point to a
;; row and column, validating a rendering and handling a table exit.

;;; Code:

(require 'seq)

(defun emacsvox-table-reader--index-rows (region rows &optional grid positions)
  "Index logical ROWS and their displayed positions in REGION.
GRID has one vector per row, with a position for each actual cell.
Keep uneven rows intact.  Reuse a flat list of POSITIONS in row order
when the adapter already has one.  A speech preview needs no positions."
  (let ((index (vconcat rows)))
    (list :region region :rows rows :source-rows index
          :row-count (length index)
          :column-count (seq-reduce (lambda (width row) (max width (length row)))
                                    (or grid index) 0)
          :source-positions grid
          :positions (or positions (mapcan (lambda (row) (append row nil)) grid)))))

(defun emacsvox-table-reader--column-titles (table)
  "Return the headings in TABLE, either separate or in the first row."
  (or (plist-get table :column-titles)
      (and (plist-get table :column-titles-p) (car (plist-get table :rows)))))

(defun emacsvox-table-reader--cell-at (table row column)
  "Select zero-based ROW and COLUMN without changing indexed TABLE.
A source cache can contain a previous selection.  Replace its coordinates
and titles in a fresh snapshot, sharing the immutable rows and positions."
  (let* ((values (aref (plist-get table :source-rows) row))
         (header (and (zerop row) (plist-get table :column-titles-p)))
         (cell (copy-sequence table)))
    (setf (plist-get cell :row-index) row
          (plist-get cell :column-index) column
          (plist-get cell :data) (nth column values)
          (plist-get cell :row-title) (unless header (car values))
          (plist-get cell :column-title)
          (nth column (emacsvox-table-reader--column-titles table)))
    cell))

(defun emacsvox-table-reader--index-at (starts position)
  "Return the last index in ordered vector STARTS at or before POSITION, or -1."
  (let ((lower 0) (upper (length starts)))
    (while (< lower upper)
      (let ((middle (/ (+ lower upper) 2)))
        (if (<= (aref starts middle) position)
            (setq lower (1+ middle))
          (setq upper middle))))
    (1- lower)))

(defun emacsvox-table-reader--bounded-row (current target last)
  "Limit TARGET to rows zero through LAST when moving from CURRENT.
At an edge, keep an out-of-range target so callers can announce the edge."
  (let ((bounded (max 0 (min target last))))
    (if (= bounded current) target bounded)))

(defun emacsvox-table-reader--destination (cell row-delta column-delta &optional limit-rows)
  "Return a non-mutating movement result for CELL and the requested deltas.
ROW-DELTA and COLUMN-DELTA use logical coordinates.  The result is
\(`cell' POSITION), (`exit' DIRECTION), or (`boundary' MESSAGE).
CELL carries complete :rows, zero-based :row-index and :column-index,
and :source-positions indexed by row and column or flat :positions in
row order.  With LIMIT-ROWS, stop a counted move at the edge row.
A further step there reports the edge direction."
  (let* ((rows (plist-get cell :rows))
         (positions (plist-get cell :source-positions))
         (current-row (plist-get cell :row-index))
         (last-row (1- (or (plist-get cell :row-count) (length rows))))
         (target (+ current-row row-delta))
         (row (if limit-rows
                  (emacsvox-table-reader--bounded-row current-row target last-row)
                target))
         (column (+ (plist-get cell :column-index) column-delta)))
    (cond
     ((< row 0) '(exit backward))
     ((> row last-row) '(exit forward))
     ((< column 0) '(boundary "Left edge of table."))
     ((>= column (length (if positions (aref positions row) (nth row rows))))
      (list 'boundary (if (zerop row-delta)
                          "Right edge of table."
                        "No cell in that row.")))
     (t
      (if-let* ((position
                 (if positions
                     (aref (aref positions row) column)
                   (nth (+ column (apply #'+ (mapcar #'length (seq-take rows row))))
                        (plist-get cell :positions)))))
          (list 'cell position)
        '(boundary "No cell at that position."))))))

(provide 'emacsvox-table-cells)
;;; emacsvox-table-cells.el ends here
