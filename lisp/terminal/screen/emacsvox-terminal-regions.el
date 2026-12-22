;;; emacsvox-terminal-regions.el --- Numbered areas of a terminal display  -*- lexical-binding: t; -*-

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

;; Regions describe physical cells on a redacted display.  Store only
;; coordinates and edge choices in the terminal buffer.  A frozen review
;; can apply the same definition to its own copy of the screen.

;;; Code:

(require 'cl-lib)
(require 'emacsvox-terminal-output)

(defvar emacsvox-terminal--region-count 20
  "Number of slots for terminal regions, including slot zero.")

(defvar-local emacsvox-terminal--region-table
    (make-vector emacsvox-terminal--region-count nil)
  "Screen rectangles indexed by number.  Copy before changing a slot.")

(defvar-local emacsvox-terminal--focus-region nil
  "Region to read in full following a relevant change.")

(defvar-local emacsvox-terminal--filter-region nil
  "Region whose changing cells trigger automatic reading.")

(defun emacsvox-terminal--region-index (id)
  "Check that ID fits the current terminal's region table."
  (let ((count (length emacsvox-terminal--region-table)))
    (unless (and (natnump id) (< id count))
      (user-error "Choose a region from 0 to %d" (1- count))))
  id)

(defun emacsvox-terminal--region (id)
  "Return the definition for ID or report an undefined region."
  (or (aref emacsvox-terminal--region-table (emacsvox-terminal--region-index id))
      (user-error "Region %d is not defined" id)))

(defun emacsvox-terminal--rectangle (first last right left)
  "Make an inclusive rectangle between FIRST and LAST in either order.
Use Term's zero-based (column . row) pairs and two edge flags.  RIGHT
and LEFT extend their respective boundaries to the edge of the display."
  (unless (and (natnump (car-safe first)) (natnump (cdr-safe first))
               (natnump (car-safe last)) (natnump (cdr-safe last)))
    (user-error "Choose two positions on the terminal screen"))
  (vector (cons (min (car first) (car last)) (min (cdr first) (cdr last)))
          (cons (max (car first) (car last)) (max (cdr first) (cdr last)))
          right left))

(defun emacsvox-terminal--record-region (id first last &optional right left)
  "Define region ID between FIRST and LAST, optionally extending RIGHT or LEFT."
  (emacsvox-terminal--region-index id)
  (let ((region (emacsvox-terminal--rectangle first last right left)))
    (setq emacsvox-terminal--region-table (copy-sequence emacsvox-terminal--region-table))
    (aset emacsvox-terminal--region-table id region)))

(defun emacsvox-terminal--set-region-watch (kind id)
  "Use region ID for KIND, either focus or filter.  Zero or nil clears it."
  (when (eql id 0) (setq id nil))
  (when id (emacsvox-terminal--region id))
  (pcase kind
    ('focus (setq emacsvox-terminal--focus-region id))
    ('filter (setq emacsvox-terminal--filter-region id))
    (_ (error "Unknown region setting %s" kind))))

(defun emacsvox-terminal--region-row (row left end)
  "Read visible cells of ROW from LEFT up to END.
Keep combining marks with their base.  Omit clipped glyphs and leave
a space for a double-width character cut by the left edge."
  (let* ((text (emacsvox-terminal--sanitize-output-row row))
         (start (emacsvox-terminal--column-index text left))
         (from (or start (emacsvox-terminal--column-index text (1+ left))))
         (to (or (emacsvox-terminal--column-index text end)
                 (emacsvox-terminal--column-index text (1- end)))))
    (if (and from to (< from to))
        (string-trim-right (concat (unless start " ") (substring text from to)) " +")
      "")))

(defun emacsvox-terminal--region-rows (region screen)
  "Extract the visible rows of REGION from the redacted SCREEN.
Clip at the current screen edges.  Treat missing cells and partial wide
glyphs as spaces.  Keep empty rows and indentation, dropping right padding."
  (let* ((first (aref region 0)) (last (aref region 1))
         (size (plist-get screen :size))
         (left (if (aref region 3) 0 (car first)))
         (end (if (aref region 2) (car size) (min (car size) (1+ (car last)))))
         (rows (nthcdr (cdr first) (plist-get screen :rows))))
    (when (< left end)
      (cl-loop for i from (cdr first) to (min (1- (cdr size)) (cdr last))
               for row = (or (pop rows) "")
               collect (emacsvox-terminal--region-row row left end)))))

(defun emacsvox-terminal--monitoring-regions-p ()
  "Whether a region controls automatic output in this terminal."
  (or emacsvox-terminal--filter-region emacsvox-terminal--focus-region))

(defun emacsvox-terminal--region-changes (before after)
  "Return rows to read for region activity between BEFORE and AFTER.
A filter selects changes.  A focus selects the entire response.  With
just a focus, watch that region itself.  Never compare different grids."
  (when (and before after
             (equal (plist-get before :generation) (plist-get after :generation))
             (eq (plist-get before :alternate-screen) (plist-get after :alternate-screen))
             (equal (plist-get before :size) (plist-get after :size)))
    (when-let* ((id (emacsvox-terminal--monitoring-regions-p))
                (watch (emacsvox-terminal--region id))
                (old (emacsvox-terminal--region-rows watch before))
                (new (emacsvox-terminal--region-rows watch after))
                ((not (equal old new))))
      (if emacsvox-terminal--focus-region
          (if (eql id emacsvox-terminal--focus-region) new
            (emacsvox-terminal--region-rows
             (emacsvox-terminal--region emacsvox-terminal--focus-region) after))
        (cl-loop for a in old for b in new unless (equal a b) collect b)))))

(provide 'emacsvox-terminal-regions)
;;; emacsvox-terminal-regions.el ends here
