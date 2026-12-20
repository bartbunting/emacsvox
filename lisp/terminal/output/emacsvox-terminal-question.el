;;; emacsvox-terminal-question.el --- Terminal questions and answer boundaries  -*- lexical-binding: t; -*-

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

;; Use redacted rows and the cursor to recognise a request for input.
;; The explanation and question each have their own reading limit.

;;; Code:

(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-area)

(defun emacsvox-terminal--question-wrap-p (row width)
  "Whether ROW reaches WIDTH cells within a question or its explanation.
Keep a word break in the last cell.  Longer runs can be pane padding."
  (and (= (string-width row) width) (not (string-suffix-p "  " row))))

(defun emacsvox-terminal--question-at-cursor (screen)
  "Return the end of an unanswered question on the cursor row of SCREEN.
Require a space for the answer after a question, field label or choice.
Ignore padding beyond the cursor, but never read an answer there."
  (when-let* (((emacsvox-terminal--visible-cursor-p screen))
              (width (car (plist-get screen :size)))
              (row (plist-get screen :cursor-row))
              (rows (plist-get screen :rows))
              (line (nth row rows))
              (column (if (plist-get screen :cursor-past-margin) width (plist-get screen :cursor-column)))
              (end (emacsvox-terminal--column-index line column))
              ((string-blank-p (substring line end)))
              (text (substring line 0 end))
              ;; Only the answer space or part of a choice may have wrapped.
              (field (if (and (> row 0) (emacsvox-terminal--question-wrap-p (nth (1- row) rows) width))
                         (concat (nth (1- row) rows) text)
                       text))
              ((emacsvox-terminal--question-ending-p field))
              ((string-match-p "[[:alnum:]]" field))
              (start (emacsvox-terminal--snapshot-row-start screen row))
              ((not (emacsvox-terminal--snapshot-range-concealed-p screen start (+ start (length line))))))
    (length (string-trim-right text))))

(defun emacsvox-terminal--continue-question (old new submitted)
  "Keep the calling prompt and answer boundary while the same field remains.
Only compare the fixed question in OLD and NEW up to a SUBMITTED answer.
A different pane or application ends the exchange."
  (when-let* ((question (plist-get old :reply-question))
              ((plist-get new :alternate-screen))
              ((not (or (plist-get new :activity) (plist-get new :mux-control))))
              ((equal (plist-get old :size) (plist-get new :size)))
              (row (plist-get question :row))
              (cursor (plist-get new :cursor-row))
              ;; A long answer can wrap while it is being typed. Once
              ;; submitted, a new row belongs to the program again.
              ((or (= row cursor)
                   (and (< row cursor) (not submitted)
                        (seq-every-p
                         (lambda (line) (= (string-width line) (car (plist-get new :size))))
                         (emacsvox-terminal--list-slice (plist-get new :rows) row cursor)))))
              (before (nth row (plist-get old :rows)))
              (after (nth row (plist-get new :rows)))
              ((string-prefix-p (substring before 0 (plist-get question :end)) after))
              ((equal (emacsvox-terminal--list-slice (plist-get old :rows) (plist-get question :start) row)
                      (emacsvox-terminal--list-slice (plist-get new :rows) (plist-get question :start) row)))
              ((emacsvox-terminal--same-area-p (emacsvox-terminal--application-area old)
                                               (emacsvox-terminal--application-area new))))
    question))

(defun emacsvox-terminal--question-text (screen question &optional review)
  "Describe QUESTION in SCREEN, keeping progress bars for explicit REVIEW.
REVIEW is the function that prepares rows for manual reading.
Join wrapped rows. Give the question its own budget so a long explanation
cannot displace it. Exclude everything typed in the answer field."
  (let* ((width (car (plist-get screen :size)))
         (rows (plist-get screen :rows))
         (row (plist-get question :row))
         (last (substring (nth row rows) 0 (plist-get question :end)))
         (render (or review #'emacsvox-terminal--bounded-output))
         (body (emacsvox-terminal--list-slice rows (plist-get question :start) row))
         lines prefix)
    (dolist (row (if review body (seq-remove #'emacsvox-terminal--progress-bar-p body)))
      (if (emacsvox-terminal--question-wrap-p row width)
          (setq prefix (concat prefix row))
        (push (concat prefix (string-trim-right row)) lines)
        (setq prefix nil)))
    (string-join
     (delq nil (list (funcall render (nreverse lines))
                     (funcall render (list (concat prefix last)))))
     "\n")))

(provide 'emacsvox-terminal-question)
;;; emacsvox-terminal-question.el ends here
