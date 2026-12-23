;;; emacsvox-eterm-regions.el --- Term window commands for shared regions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Eterm, Terminal emulation, Spoken Output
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

;; Term's window commands use zero-based (column . row) pairs from the
;; live pointer and mark.  The shared region commands accept one-based
;; row and column numbers.  Both sets of commands use the same regions.

;;; Code:

;; Honour values set before Term loads, including the size of the table.
(defvaralias 'emacsvox-eterm-maximum-windows 'emacsvox-terminal--region-count)
(defvaralias 'emacsvox-eterm-window-table 'emacsvox-terminal--region-table)
(defvaralias 'emacsvox-eterm-focus-window 'emacsvox-terminal--focus-region)
(defvaralias 'emacsvox-eterm-filter-window 'emacsvox-terminal--filter-region)

(require 'emacsvox-eterm-pointer)
(require 'emacsvox-terminal-region-commands)

(defun emacsvox-eterm-make-window (top-left bottom-right right-stretch left-stretch)
  (emacsvox-terminal--rectangle top-left bottom-right right-stretch left-stretch))

(defun emacsvox-eterm-window-top-left (w) (aref w 0))
(defun emacsvox-eterm-window-bottom-right (w) (aref w 1))
(defun emacsvox-eterm-window-right-stretch (w) (aref w 2))
(defun emacsvox-eterm-window-left-stretch (w) (aref w 3))

(defun emacsvox-eterm-coordinate-within-window-p (coordinate id)
  "Whether COORDINATE is inside region ID, including stretched edges."
  (when (and coordinate id)
    (let* ((window (emacsvox-eterm-get-window id))
           (first (emacsvox-eterm-window-top-left window))
           (last (emacsvox-eterm-window-bottom-right window)))
      (and (<= (cdr first) (cdr coordinate) (cdr last))
           (or (emacsvox-eterm-window-left-stretch window)
               (<= (car first) (car coordinate)))
           (or (emacsvox-eterm-window-right-stretch window)
               (<= (car coordinate) (car last)))))))

(defun emacsvox-eterm-return-window-contents (eterm-window)
  "Return visible text in ETERM-WINDOW from the retained terminal display."
  (string-join (emacsvox-terminal--region-rows
                eterm-window (emacsvox-terminal--region-display)) "\n"))

(defun emacsvox-eterm-record-window
    (window-id top-left bottom-right &optional right-stretch left-stretch)
  "Record WINDOW-ID between TOP-LEFT and BOTTOM-RIGHT.
Extend to the edges named by RIGHT-STRETCH and LEFT-STRETCH."
  (emacsvox-terminal--record-region
   window-id top-left bottom-right right-stretch left-stretch))

(defun emacsvox-eterm-get-window (id)
  "Return the definition of terminal region ID."
  (emacsvox-terminal--region id))

(defun emacsvox-eterm-define-window (id)
  "Define region ID between the Term review mark and live pointer."
  (interactive "nDefine region number: ")
  (let ((first (emacsvox-eterm-position-to-coordinates emacsvox-eterm-marker))
        (last (emacsvox-eterm-position-to-coordinates emacsvox-eterm-pointer)))
    (emacsvox-terminal-define-region
     id (1+ (cdr first)) (1+ (car first)) (1+ (cdr last)) (1+ (car last))
     (y-or-n-p "Extend to the right edge? ") (y-or-n-p "Extend to the left edge? "))))

(defun emacsvox-eterm-speak-window (id)
  "Read terminal region ID."
  (interactive "nRead region number: ")
  (emacsvox-terminal-speak-region id))

(defun emacsvox-eterm-yank-window (id)
  "Insert the visible text of terminal region ID at point."
  (interactive "nInsert region number: ")
  (insert (emacsvox-eterm-return-window-contents (emacsvox-eterm-get-window id)))
  (emacsvox-icon 'yank-object)
  (message "Inserted region %d" id))

(defun emacsvox-eterm-describe-window (id)
  "Describe the bounds and monitoring settings of terminal region ID."
  (interactive "nDescribe region number: ")
  (emacsvox-terminal-describe-region id))

(defun emacsvox-eterm-set-focus-window (flag)
  "Choose a region to read.  A prefix argument FLAG clears the focus."
  (interactive "P")
  (emacsvox-terminal-set-focus-region
   (if flag 0 (read-number "Focus region, 0 for none: "))))

(defun emacsvox-eterm-set-filter-window (flag)
  "Choose a region to watch.  A prefix argument FLAG clears the filter."
  (interactive "P")
  (emacsvox-terminal-set-filter-region
   (if flag 0 (read-number "Filter region, 0 for none: "))))

(defun emacsvox-eterm-toggle-focus-window ()
  "Clear the focus or focus on region 1."
  (interactive)
  (emacsvox-terminal-set-focus-region (if emacsvox-eterm-focus-window 0 1)))

(defun emacsvox-eterm-toggle-filter-window ()
  "Clear the filter or watch region 1."
  (interactive)
  (emacsvox-terminal-set-filter-region (if emacsvox-eterm-filter-window 0 1)))

(defun emacsvox-eterm-speak-predefined-window ()
  "Read the terminal region selected with a digit from 0 to 9."
  (interactive)
  (emacsvox-eterm-speak-window (- last-input-event ?0)))

(defun emacsvox-eterm-activity-window (window)
  "Whether the program cursor is inside WINDOW."
  (emacsvox-eterm-coordinate-within-window-p
   (cons (term-current-column) (term-current-row))
   window))

(provide 'emacsvox-eterm-regions)
;;; emacsvox-eterm-regions.el ends here
