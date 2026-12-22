;;; emacsvox-terminal-lines.el --- Account for completed terminal lines  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Bound the completed output for one burst. Read redacted rows and
;; meter evidence without owning terminal positions, input or timers.

;;; Code:

(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-progress)

(eval-when-compile (require 'cl-lib))

(defvar emacsvox-eat-running-output)

(cl-defstruct (emacsvox-terminal--lines (:constructor emacsvox-terminal--make-lines) (:copier nil))
  "Redacted rows in reverse order and the limits for one speech burst.
Count every completed line, even if only a prefix fits. Latest can
still track a more recent row after the ordinary budget is spent."
  rows (count 0) (characters 0) truncated latest)

(defvar-local emacsvox-terminal--pending-lines nil
  "Completed lines since the last settlement or interruption.")

(defun emacsvox-terminal--clear-completed-output ()
  "Release the completed rows and their counters together."
  (setq emacsvox-terminal--pending-lines nil))

(defun emacsvox-terminal--line-batch ()
  "Allocate a collection only when the burst contains output."
  (or emacsvox-terminal--pending-lines
      (setq emacsvox-terminal--pending-lines (emacsvox-terminal--make-lines))))

(defun emacsvox-terminal--mark-output-truncated ()
  "Report a scan that had to start partway through the output."
  (setf (emacsvox-terminal--lines-truncated (emacsvox-terminal--line-batch)) t))

(defun emacsvox-terminal--completed-count ()
  "Number of logical lines seen before the current unfinished row."
  (if emacsvox-terminal--pending-lines
      (emacsvox-terminal--lines-count emacsvox-terminal--pending-lines)
    0))

(defun emacsvox-terminal--latest-completed-row ()
  "Return the last sampled line with confirmed meter cells removed."
  (when emacsvox-terminal--pending-lines
    (emacsvox-terminal--finish-output-row
     (emacsvox-terminal--lines-latest emacsvox-terminal--pending-lines))))

(defun emacsvox-terminal--line-room (&optional independent)
  "Return the remaining character budget for a completed line.
An INDEPENDENT preview of a question or sampled line has its own limit."
  (let ((limit (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-characters)))
    (if (or independent (not emacsvox-terminal--pending-lines)) limit
      (max 0 (- limit (emacsvox-terminal--lines-characters emacsvox-terminal--pending-lines))))))

(defun emacsvox-terminal--retain-output-row (text truncated &optional cut)
  "Count redacted TEXT, respecting TRUNCATED and a potential meter CUT.
The meter may finish rendering in a later chunk of the same burst."
  (let ((lines (emacsvox-terminal--line-batch)))
    (when (and cut (not truncated)
               (emacsvox-terminal--confirmed-meter-cut-p text cut (emacsvox-terminal--lines-rows lines)))
      (setq text (substring text 0 cut) cut nil))
    (when (and (eq emacsvox-eat-running-output 'latest) (not (string-blank-p text)))
      (setf (emacsvox-terminal--lines-latest lines)
            (cond (truncated (concat text " … output truncated"))
                  (cut (cons text cut))
                  (t text))))
    (cl-incf (emacsvox-terminal--lines-count lines))
    (when (<= (emacsvox-terminal--lines-count lines)
              (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-lines))
      (let ((room (emacsvox-terminal--line-room)))
        (when (> (length text) room)
          (setq text (substring text 0 room) truncated t))
        (push (if (and cut (not truncated)) (cons text cut) text)
              (emacsvox-terminal--lines-rows lines))
        (cl-incf (emacsvox-terminal--lines-characters lines) (1+ (length text)))
        (when truncated (setf (emacsvox-terminal--lines-truncated lines) t))))))

(defun emacsvox-terminal--rendered-rows ()
  "Return the completed count and whole redacted rows in display order.
Only whole rows can corroborate a scrolled view."
  (when-let* ((lines emacsvox-terminal--pending-lines)
              ((not (emacsvox-terminal--lines-truncated lines)))
              (rows (emacsvox-terminal--lines-rows lines)))
    (let (ordered)
      (dolist (row rows)
        (push (emacsvox-terminal--finish-output-row row) ordered))
      (cons (emacsvox-terminal--lines-count lines) ordered))))

(defun emacsvox-terminal--collected-output-text (&optional question)
  "Return pending output with QUESTION after any omission notice."
  (let* ((lines emacsvox-terminal--pending-lines)
         (rows (and lines (emacsvox-terminal--lines-rows lines)))
         (text (mapconcat #'emacsvox-terminal--finish-output-row (reverse rows) "\n"))
         (omitted (- (emacsvox-terminal--completed-count) (length rows))))
    (setq text (emacsvox-terminal--with-output-notices
                text (and lines (emacsvox-terminal--lines-truncated lines)) omitted))
    (when question
      (setq text (if (string-blank-p text) question (concat text "\n" question))))
    (unless (string-empty-p (string-trim text)) text)))

(provide 'emacsvox-terminal-lines)
;;; emacsvox-terminal-lines.el ends here
