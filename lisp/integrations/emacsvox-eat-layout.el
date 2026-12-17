;;; emacsvox-eat-layout.el --- Locate the active EAT terminal pane -*- lexical-binding: t; -*-


;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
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

;; Work only with rendered, redacted cells.  A pane has its own coordinates.
;; Keep the complete terminal separately for explicit screen review.

;;; Code:

(require 'emacsvox-eat-screen)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-eat--outer-screen nil
  "Redacted full display for explicit review when automatic speech uses a pane.")

(defun emacsvox-eat--column-index (row column)
  "Return the character boundary at display COLUMN in ROW.
Keep combining marks with their base.  Refuse cuts through a wide cell."
  (if (not (string-match-p "[^[:ascii:]]" row))
      (min column (length row))
    (let ((i 0) (width 0))
      (while (and (< i (length row))
                  (or (< width column) (= (char-width (aref row i)) 0)))
        (cl-incf width (char-width (aref row i)))
        (cl-incf i))
      (and (<= width column) i))))

(defun emacsvox-eat--pane-screen (screen layer)
  "Extract the rows, styles and relative cursor in LAYER of SCREEN.
Bounds are half open and measured in terminal cells.  Trailing padding
before a vertical border is outside the input.  Keep spaces up to the
cursor and never copy styles from a neighbouring pane."
  (pcase-let* ((`(,_ ,_ ,top ,left ,bottom ,right) layer)
               (row (plist-get screen :cursor-row))
               (column (plist-get screen :cursor-column))
               (styles (plist-get screen :styles))
               (starts (emacsvox-eat--row-start-offsets (plist-get screen :text)))
               (source (nthcdr top (plist-get screen :rows)))
               (pos 0) (lines nil) (runs nil) (cursor nil))
    (catch 'invalid
      (unless (and (<= top row (1- bottom)) (<= left column (1- right)))
        (throw 'invalid nil))
      (cl-loop for y from top below bottom
               for line = (pop source)
               for begin = (aref starts y)
               for a = (emacsvox-eat--column-index line left)
               for b = (emacsvox-eat--column-index line right)
               do
               (unless (and a b) (throw 'invalid nil))
               (let* ((raw (substring line a b))
                      (offset (and (= y row) (- (plist-get screen :cursor-offset) begin a)))
                      (trim (if (= right (car (plist-get screen :size)))
                                (length raw)
                              (length (string-trim-right raw))))
                      (len (max trim (or offset 0))))
                 (when offset
                   (unless (<= 0 offset (length raw)) (throw 'invalid nil))
                   (setq cursor (+ pos offset)))
                 (push (substring raw 0 len) lines)
                 (let ((start (+ begin a)) (end (+ begin a len)))
                   (while (and styles (<= (cadar styles) start)) (pop styles))
                   (cl-loop for (from to face) in styles while (< from end)
                            for lo = (max start from) for hi = (min end to)
                            when (< lo hi)
                            do (push (list (+ pos (- lo start)) (+ pos (- hi start)) face) runs)))
                 (cl-incf pos (1+ len))))
      (setq lines (nreverse lines))
      (let ((view (copy-sequence screen))
            (fields (list :rows lines :text (string-join lines "\n") :styles (nreverse runs)
                          :size (cons (- right left) (- bottom top))
                          :cursor-row (- row top) :cursor-column (- column left)
                          :cursor-offset cursor
                          :layout (append (plist-get screen :layout) (list layer)))))
        (while fields
          (setq view (plist-put view (pop fields) (pop fields))))
        view))))

(defun emacsvox-eat--border-columns (line)
  "Return the display columns of potential tmux dividers in LINE."
  (let ((pos 0) columns)
    (while (string-match "[│┃║┼┤├╬╣╠]" line pos)
      (push (string-width (substring line 0 (match-beginning 0))) columns)
      (setq pos (match-end 0)))
    (nreverse columns)))

(defun emacsvox-eat--tmux-columns (lines)
  "Find vertical borders that continue through every row of LINES."
  (let ((columns (emacsvox-eat--border-columns (car lines))))
    (while (and columns (setq lines (cdr lines)))
      (let ((more (emacsvox-eat--border-columns (car lines))))
        (setq columns (seq-filter (lambda (x) (memq x more)) columns))))
    columns))

(defun emacsvox-eat--caption-window (caption)
  "Return the GNU Screen window number at the start of CAPTION."
  (and (string-match (rx string-start (* blank) (group (+ digit)) (+ blank) (not blank))
                     caption)
       (match-string 1 caption)))

(defun emacsvox-eat--screen-columns (screen lines top caption starts)
  "Locate GNU Screen borders in LINES above the numbered CAPTION.
They are inverse spaces at one column on every row.  Require a window
title on each side.  A highlighted space in a file is insufficient."
  (when (string-match-p (rx (not blank) (+ blank) (+ digit) blank (not blank)) caption)
    (let ((pos 0) (first (car lines)) columns)
      (while (string-match " " first pos)
        (let* ((index (match-beginning 0))
               (x (string-width (substring first 0 index)))
               (cut (emacsvox-eat--column-index caption x)))
          (setq pos (1+ index))
          (when (and cut (< cut (1- (length caption)))
                     (= (aref caption cut) ?\s)
                     (emacsvox-eat--caption-window (substring caption 0 cut))
                     (emacsvox-eat--caption-window (substring caption (1+ cut)))
                     (cl-loop for line in lines for y from top
                              for i = (emacsvox-eat--column-index line x)
                              always (and i (< i (length line)) (= (aref line i) ?\s)
                                          (let ((offset (+ (aref starts y) i)))
                                            (emacsvox-eat--inverse-range-p
                                             screen offset (1+ offset))))))
            (push x columns))))
      (nreverse columns))))

(defun emacsvox-eat--pane-layer (screen)
  "Identify the rectangle containing the cursor on a divided SCREEN.
Require a complete boundary.  Horizontal borders span the available
width.  Vertical borders span the selected band.  A GNU Screen caption
belongs to the region immediately above it."
  (when-let* ((size (plist-get screen :size))
              (width (car size)) (height (cdr size))
              (rows (plist-get screen :rows))
              ((= (length rows) height))
              (row (plist-get screen :cursor-row))
              (col (plist-get screen :cursor-column))
              (area (emacsvox-eat--application-area screen))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom))
              ((<= top row (1- bottom))))
    (let* ((id (plist-get area :window))
           (gnu (eq (car id) 'screen))
           (starts (and gnu (emacsvox-eat--row-start-offsets (plist-get screen :text))))
           (left 0) (right width) divided)
      (cl-loop for line in (nthcdr top rows) for y from top below bottom
               when (if gnu
                        (emacsvox-eat--screen-caption screen line (aref starts y))
                      (and (= (string-width line) width)
                           (string-match-p (rx string-start (+ (any "─━═┬┴┼╦╩╬")) string-end)
                                           line)))
               do (setq divided t)
               (if (< y row) (setq top (1+ y)) (setq bottom y) (cl-return)))
      (when (and (<= top row (1- bottom)) (>= (- bottom top) 2))
        (let* ((lines (emacsvox-eat--list-slice rows top bottom))
               (caption (and gnu (nth bottom rows)))
               (columns (if caption (emacsvox-eat--screen-columns screen lines top caption starts)
                          (emacsvox-eat--tmux-columns lines))))
          (dolist (x columns)
            (if (< x col) (setq left (1+ x)) (setq right (min x right))))
          (when (and (or divided columns) (<= left col (1- right)))
            (if caption
                (when-let* ((a (emacsvox-eat--column-index caption left))
                            (b (emacsvox-eat--column-index caption right))
                            (number (emacsvox-eat--caption-window (substring caption a b))))
                  (list 'screen (list 'screen number) top left bottom right))
              (list 'tmux id top left bottom right))))))))

(defun emacsvox-eat--active-screen (screen)
  "Return the active pane of a redacted SCREEN, or the undivided display."
  (if-let* (((plist-get screen :alternate-screen))
            ((or (string-match-p "[│┃║─━═]" (plist-get screen :text))
                 (eq 'screen (car (plist-get (emacsvox-eat--application-area screen) :window)))))
            (layer (emacsvox-eat--pane-layer screen))
            (view (emacsvox-eat--pane-screen screen layer)))
      view
    screen))

(defun emacsvox-eat--capture-view (&optional retain)
  "Capture the view for automatic feedback, retaining the full screen on RETAIN."
  (let* ((raw (emacsvox-eat--capture-screen))
         (view (emacsvox-eat--active-screen raw)))
    (when retain (setq emacsvox-eat--outer-screen (unless (eq raw view) raw)))
    view))

(defun emacsvox-eat--inactive-refresh-p (before old new)
  "Whether only the surroundings changed from BEFORE while OLD became NEW.
Leave the active timer and keys alone. An identical redraw of the
whole terminal can still answer a deliberate clear or Vim command."
  (and before emacsvox-eat--outer-screen
       (or (not (equal (plist-get before :text) (plist-get emacsvox-eat--outer-screen :text)))
           (not (equal (plist-get before :styles) (plist-get emacsvox-eat--outer-screen :styles))))
       (cl-every (lambda (key) (equal (plist-get old key) (plist-get new key)))
                 '(:generation :layout :size :cursor-offset :cursor-type :cursor-past-margin
                   :display-beginning :text :styles))))

(provide 'emacsvox-eat-layout)
;;; emacsvox-eat-layout.el ends here
