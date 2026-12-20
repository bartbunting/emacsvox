;;; emacsvox-terminal-coverage.el --- Identify content left behind by a terminal control  -*- lexical-binding: t; -*-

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

;; Compare a control with the display after it closes.  Mask verified
;; remnants when interpreting a reply and keep the original rows for review.

;;; Code:

(require 'emacsvox-terminal-area)

(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--border-resume-offset (_activity old row line)
  "Recognise a returning prompt over the bottom of OLD at ROW in LINE."
  (when (and (string-match-p (rx string-start "└" (+ "─") "┘" string-end)
                             (nth row (plist-get old :rows)))
             (string-suffix-p "─┘" line))
    0))

(defun emacsvox-terminal--covered-row-limit (old new limit width)
  "Check the old drawing from LIMIT onwards in NEW against OLD.
A question can replace a whole row up to WIDTH.  Only release that
row if the last visible cell of the old frame has gone too."
  (cond
   ((or (equal old new)
        (when-let* ((i (emacsvox-terminal--column-index old limit))
                    (j (emacsvox-terminal--column-index new limit)))
          (equal (substring old i) (substring new j))))
    limit)
   (width
    (let* ((edge (string-trim-right old))
           (x (1- (string-width edge)))
           (i (and (>= x 0) (emacsvox-terminal--column-index new x))))
      (when (and i (or (= i (length new))
                       (/= (aref new i) (aref edge (1- (length edge))))))
        width)))))

(defun emacsvox-terminal--covered-rows (old new box area &optional question)
  "Verify the remaining rows of BOX in AREA against OLD and NEW.
A candidate QUESTION can extend through the old frame to the cursor.
Check the remaining suffix there as well.  A shell reply can pass
the bottom of a box if the whole drawing stays in place."
  (when-let* ((box)
              ((equal (plist-get old :size) (plist-get new :size)))
              ((emacsvox-terminal--same-area-p (emacsvox-terminal--application-area old) area))
              (row (plist-get new :cursor-row)))
    (let ((column (plist-get new :cursor-column))
          (width (and question (car (plist-get new :size))))
          limits)
      (catch 'uncertain
        (cl-loop for limit in (cdr box) for y from (car box)
                 for a = (nth y (plist-get old :rows))
                 for b = (nth y (plist-get new :rows))
                 do (unless (and limit a b) (throw 'uncertain nil))
                 (when (and (= row y) (> column limit))
                   (unless question (throw 'uncertain nil))
                   (setq limit column))
                 (if-let* ((cut (emacsvox-terminal--covered-row-limit a b limit width)))
                     (push cut limits)
                   (throw 'uncertain nil)))
        ;; A question can move upwards after a complete repaint. If any
        ;; old cells remain, their vertical position is no longer certain.
        (when (or (not (plist-get old :covered-rows))
                  (<= (plist-get old :cursor-row) row)
                  (and width (seq-every-p (lambda (cut) (= cut width)) limits)))
          (cons (car box) (nreverse limits)))))))

(defun emacsvox-terminal--uncovered-view (screen &optional bounds)
  "Exclude verified old box cells from a reply or question at BOUNDS.
Keep SCREEN intact for review and all decisions about sending input."
  (if-let* ((box (or bounds (plist-get screen :covered-rows))))
      (let ((limits (cdr box))
            (row (plist-get screen :cursor-row))
            (column (plist-get screen :cursor-column)))
        ;; Scroll alignment compares the complete redacted rows, even
        ;; when the application no longer covers the same place.
        (plist-put
         (plist-put (copy-sequence screen) :display-rows (plist-get screen :rows)) :rows
         (cl-loop for line in (plist-get screen :rows) for y from 0
                  for cut = (and (>= y (car box)) limits (emacsvox-terminal--column-index line (pop limits)))
                  for visible = (if cut (substring line 0 cut) line)
                  for end = (length (string-trim-right visible))
                  collect (substring visible 0
                                     (if (= y row)
                                         (max end (or (emacsvox-terminal--column-index visible column) 0))
                                       end)))))
    screen))

(defun emacsvox-terminal--reply-history (screen top end)
  "Return the original redacted rows from TOP up to END for alignment."
  (emacsvox-terminal--list-slice (or (plist-get screen :display-rows) (plist-get screen :rows))
               top end))

(defun emacsvox-terminal--compatible-coverage-p (before after)
  "Whether a reply can exclude the same cells in BEFORE and AFTER.
Changes to an old box above the command cannot contaminate its reply."
  (let ((box (plist-get before :covered-rows)))
    (or (not box) (equal box (plist-get after :covered-rows))
        (>= (plist-get before :cursor-row) (+ (car box) (length (cdr box)))))))

(provide 'emacsvox-terminal-coverage)
;;; emacsvox-terminal-coverage.el ends here
