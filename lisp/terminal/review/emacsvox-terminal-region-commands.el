;;; emacsvox-terminal-region-commands.el --- Review numbered screen regions  -*- lexical-binding: t; -*-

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

;; Definitions belong to the terminal.  Read cells from the display
;; under review, so a live redraw cannot change a frozen selection.

;;; Code:

(require 'emacsvox-terminal-regions)
(require 'emacsvox-terminal-review-mode)

(defun emacsvox-terminal--region-display ()
  "Return the full redacted screen for the current terminal or review."
  (let ((frozen (derived-mode-p 'emacsvox-eat-review-mode)))
    (when (and frozen (not (eq emacsvox-terminal-review--view 'screen)))
      (user-error "Press s to show the frozen terminal screen first"))
    (with-current-buffer (emacsvox-terminal--control-buffer)
      (emacsvox-terminal--ensure-review-context))
    (or (if frozen emacsvox-terminal-review--snapshot (emacsvox-terminal--retained-display))
        (user-error "No terminal screen is available"))))

(defun emacsvox-terminal--marked-cell (position)
  "Return the one-based row and column at POSITION in frozen review."
  (save-excursion
    (goto-char position)
    (goto-char (emacsvox-terminal-review--row-position))
    (let ((row (emacsvox-terminal-review--row-at-point)))
      (unless row (user-error "Choose a position on the frozen screen"))
      (list (1+ row) (1+ (current-column))))))

(defun emacsvox-terminal--read-region-definition ()
  "Read a number, two screen positions and two edge choices."
  (let* ((corners (when (and (derived-mode-p 'emacsvox-eat-review-mode)
                             (eq emacsvox-terminal-review--view 'screen)
                             (use-region-p))
                    (append (emacsvox-terminal--marked-cell (mark))
                            (emacsvox-terminal--marked-cell (point)))))
         (id (read-number "Define region number: ")))
    (with-current-buffer (emacsvox-terminal--control-buffer)
      (emacsvox-terminal--region-index id))
    (append (list id)
            (or corners (list (read-number "First row: ") (read-number "First column: ")
                              (read-number "Last row: ") (read-number "Last column: ")))
            (list (y-or-n-p "Extend to the right edge? ")
                  (y-or-n-p "Extend to the left edge? ")))))

(defun emacsvox-terminal--region-description (id)
  "Describe region ID in the source buffer with one-based coordinates."
  (let* ((region (emacsvox-terminal--region id))
         (first (aref region 0))
         (last (aref region 1)))
    (format "Region %d. Row %d, %s to row %d, %s%s%s"
            id (1+ (cdr first))
            (if (aref region 3) "left edge" (format "column %d" (1+ (car first))))
            (1+ (cdr last))
            (if (aref region 2) "right edge" (format "column %d" (1+ (car last))))
            (if (eql id emacsvox-terminal--focus-region) ". Focus" "")
            (if (eql id emacsvox-terminal--filter-region) ". Filter" ""))))

(defun emacsvox-terminal-describe-region (id)
  "Speak the bounds, focus and filter settings for terminal region ID."
  (interactive "nDescribe region number: ")
  (emacsvox-terminal--submit-review
   (with-current-buffer (emacsvox-terminal--control-buffer)
     (emacsvox-terminal--region-description id))
   'output-navigation))

(defun emacsvox-terminal-define-region
    (id row column last-row last-column &optional right left)
  "Define terminal region ID in the current terminal buffer.
Use one-based ROW and COLUMN through LAST-ROW and LAST-COLUMN,
including both corner cells.  RIGHT and LEFT extend the region to
the corresponding screen edges, even after resizing.  In frozen
screen review, an active mark and point supply the two corners."
  (interactive (emacsvox-terminal--read-region-definition))
  (let ((size (plist-get (emacsvox-terminal--region-display) :size)))
    (unless (and (integerp row) (integerp last-row) (integerp column) (integerp last-column)
                 (<= 1 row (cdr size)) (<= 1 last-row (cdr size))
                 (<= 1 column (car size)) (<= 1 last-column (car size)))
      (user-error "Choose rows 1 to %d and columns 1 to %d" (cdr size) (car size)))
    (with-current-buffer (emacsvox-terminal--control-buffer)
      (emacsvox-terminal--record-region id (cons (1- column) (1- row))
                                        (cons (1- last-column) (1- last-row)) right left)
      (when (or (eql id emacsvox-terminal--focus-region)
                (eql id emacsvox-terminal--filter-region))
        (emacsvox-terminal--discard-automatic-feedback))))
  (emacsvox-terminal-describe-region id))

(defun emacsvox-terminal--read-region-rows (id)
  "Read region ID from the current live or frozen display."
  (let ((screen (emacsvox-terminal--region-display)))
    (with-current-buffer (emacsvox-terminal--control-buffer)
      (or (emacsvox-terminal--region-rows (emacsvox-terminal--region id) screen)
          (user-error "Region %d is outside this screen" id)))))

(defun emacsvox-terminal-speak-region (id)
  "Read numbered region ID from the live or frozen terminal screen.
The number keys 1 through 9 select a region directly."
  (interactive
   (list (if (and (integerp last-command-event) (<= ?1 last-command-event ?9))
             (- last-command-event ?0)
           (read-number "Read region number: "))))
  (let ((rows (emacsvox-terminal--read-region-rows id)))
    (emacsvox-terminal--submit-review
     (if (cl-every #'string-blank-p rows) (format "Region %d is blank" id)
       (emacsvox-terminal--bounded-review-output rows))
     'output-navigation)))

(defun emacsvox-terminal-copy-region (id)
  "Copy the visible text of terminal region ID to the kill ring.
Keep row breaks and indentation.  Omit trailing spaces and concealed text."
  (interactive "nCopy region number: ")
  (let ((rows (emacsvox-terminal--read-region-rows id)))
    (when (cl-every #'string-blank-p rows) (user-error "Region %d is blank" id))
    (kill-new (string-join rows "\n"))
    (emacsvox-terminal--submit-review (format "Copied region %d" id) 'output-navigation)))

(defun emacsvox-terminal--configure-region (kind id)
  "Change the source terminal's KIND of monitoring to ID."
  (let ((choice
         (with-current-buffer (emacsvox-terminal--control-buffer)
           (prog1
               (if (eq kind 'both)
                   (progn
                     (emacsvox-terminal--set-region-watch 'focus nil)
                     (emacsvox-terminal--set-region-watch 'filter nil))
                 (emacsvox-terminal--set-region-watch kind id))
             (emacsvox-terminal--discard-automatic-feedback)))))
    (emacsvox-terminal--submit
     (if (eq kind 'both) "Region monitoring off"
       (let ((label (if (eq kind 'focus) "Focus" "Filter")))
         (if choice (format "%s region %d" label choice) (concat label " off"))))
     (emacsvox-terminal--facts 'command-interaction 'state-changed)
     'state-change 'button)))

(defun emacsvox-terminal-set-focus-region (id)
  "Read region ID in full when its text changes in this terminal.
If a filter is active, changes in the filter trigger reading instead.
Use zero or a prefix argument to clear the focus."
  (interactive (list (if current-prefix-arg 0 (read-number "Focus region, 0 for none: "))))
  (emacsvox-terminal--configure-region 'focus id))

(defun emacsvox-terminal-set-filter-region (id)
  "Limit automatic output to changed rows inside region ID in this terminal.
With a focus region, changes here trigger reading the focus region.
Use zero or a prefix argument to clear the filter."
  (interactive (list (if current-prefix-arg 0 (read-number "Filter region, 0 for none: "))))
  (emacsvox-terminal--configure-region 'filter id))

(defun emacsvox-terminal-stop-region-monitoring ()
  "Clear the focus and filter in this terminal.  Keep all region definitions."
  (interactive)
  (emacsvox-terminal--configure-region 'both nil))

(defvar emacsvox-terminal-region-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "d") #'emacsvox-terminal-define-region)
    (define-key map (kbd "s") #'emacsvox-terminal-speak-region)
    (define-key map (kbd "i") #'emacsvox-terminal-describe-region)
    (define-key map (kbd "c") #'emacsvox-terminal-copy-region)
    (define-key map (kbd "f") #'emacsvox-terminal-set-focus-region)
    (define-key map (kbd "t") #'emacsvox-terminal-set-filter-region)
    (define-key map (kbd "0") #'emacsvox-terminal-stop-region-monitoring)
    (cl-loop for key from ?1 to ?9 do
             (define-key map (vector key) #'emacsvox-terminal-speak-region))
    map)
  "Commands for numbered regions in a terminal or its frozen screen.")

(provide 'emacsvox-terminal-region-commands)
;;; emacsvox-terminal-region-commands.el ends here
