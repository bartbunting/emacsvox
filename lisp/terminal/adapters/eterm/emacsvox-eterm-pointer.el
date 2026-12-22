;;; emacsvox-eterm-pointer.el --- Live Term review position  -*- lexical-binding: t; -*-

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

;; Only the review markers move.  Keep navigation independent of speech,
;; child input, advice and the keymaps used to enter dedicated review.

;;; Code:

(require 'emacsvox-eterm-display)
(require 'seq)

(defvar term-home-marker)

(defvar-local emacsvox-eterm-pointer nil
  "Live reading position in the Term buffer, independent of point.")

(defvar-local emacsvox-eterm-marker nil
  "Mark for copying text or defining a region with the live pointer.")

(defvar-local emacsvox-eterm-pointer-mode t
  "Whether the live pointer stays independent when Term receives output.
Use \\[emacsvox-eterm-toggle-pointer-mode] to change it.")

(defun emacsvox-eterm--init-pointer ()
  "Start a new pointer and mark at point in this Term buffer."
  (setq emacsvox-eterm-pointer (copy-marker (point))
        emacsvox-eterm-marker (copy-marker (point))))

(defun emacsvox-eterm--follow-cursor (cursor)
  "Track CURSOR on output when independent review is off."
  (when (and cursor (not emacsvox-eterm-pointer-mode) (markerp emacsvox-eterm-pointer))
    (set-marker emacsvox-eterm-pointer cursor)))

(defun emacsvox-eterm--place-pointer (position)
  "Place the pointer at POSITION within the live screen."
  (set-marker emacsvox-eterm-pointer
              (max (point-min) term-home-marker (min position (point-max)))))

(defun emacsvox-eterm--mark-pointer ()
  "Set the live mark and return its screen coordinates."
  (let ((coordinates (emacsvox-eterm-position-to-coordinates emacsvox-eterm-pointer)))
    (set-marker emacsvox-eterm-marker emacsvox-eterm-pointer)
    coordinates))

(defun emacsvox-eterm-coordinates-to-position (coordinates)
  "Return the position of COORDINATES without inserting screen padding."
  (save-excursion
    (goto-char term-home-marker)
    (forward-line (cdr coordinates))
    (move-to-column (car coordinates))
    (point)))

(defun emacsvox-eterm-position-to-coordinates (pos)
  "Translate buffer position POS to a zero-based (column . row) pair."
  (let ((coordinates (emacsvox-terminal--cursor-coordinates
                      pos term-home-marker (point-max))))
    (unless coordinates (user-error "Choose a position on the live screen"))
    (cons (cdr coordinates) (car coordinates))))

(defun emacsvox-eterm--step-pointer (unit count)
  "Move the review pointer by COUNT steps of UNIT on the live screen.
Return :first or :last if the pointer is already at that limit.
A partial move reaches the last available destination."
  (save-excursion
    (save-restriction
      (narrow-to-region (max (point-min) term-home-marker) (point-max))
      (goto-char emacsvox-eterm-pointer)
      ;; A repaint can leave an independent marker above the new grid.
      (when (< emacsvox-eterm-pointer (point-min))
        (set-marker emacsvox-eterm-pointer (point-min)))
      (let* ((start (point))
             (limit
              (if (eq unit 'line)
                  (let* ((row (1- (line-number-at-pos)))
                         (destination (emacsvox-terminal--review-destination
                                       (+ row count) (line-number-at-pos (point-max)))))
                    (forward-line (- (car destination) row))
                    (and (= row (car destination)) (cdr destination)))
                (pcase unit
                  ('char (goto-char (+ start count)))
                  ('word (forward-word count)))
                (and (/= count 0) (= start (point))
                     (if (< count 0) :first :last)))))
        (unless limit (set-marker emacsvox-eterm-pointer (point)))
        limit))))

(defun emacsvox-eterm--find-text (text direction)
  "Move the pointer to visible TEXT in DIRECTION, returning nil on failure."
  (save-excursion
    (save-match-data
      (let ((forward (> direction 0)) found)
        (goto-char (max term-home-marker emacsvox-eterm-pointer))
        (while (and (not found)
                    (if forward (search-forward text nil t)
                      (search-backward text term-home-marker t)))
          (let ((begin (match-beginning 0)) (end (match-end 0)))
            (if (seq-some (lambda (run) (memq 'concealed (plist-get (caddr run) :traits)))
                          (emacsvox-terminal--style-runs begin end))
                ;; A visible occurrence can overlap the hidden match.
                (goto-char (if forward (1+ begin) (1- end)))
              (setq found (point)))))
        (when found (emacsvox-eterm--place-pointer found))))))

(provide 'emacsvox-eterm-pointer)
;;; emacsvox-eterm-pointer.el ends here
