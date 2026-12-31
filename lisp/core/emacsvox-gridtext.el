;;; emacsvox-gridtext.el --- Filter columnar text  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, gridtext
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

;; Use Gridtext to browse fixed-width text as a table.  Select the
;; rows, then give the character positions of the separators.  Count
;; from one on each line.  For example, (4 11) skips characters 4
;; and 11 and creates three columns.  On a short line, the final
;; value stays in its column and later cells are empty.

;;; Code:

;;  required modules

(require 'emacsvox-preamble)
(require 'emacsvox-table)
(require 'emacsvox-table-ui)

;;;   variables

(defvar emacsvox-gridtext-current-grid nil
  "List that records currently active grid for this
buffer.")

(make-variable-buffer-local 'emacsvox-gridtext-current-grid)

;;;   helpers

(defun emacsvox-gridtext-generate-key ()
  "Generates a key for current context.
The key is used when persisting out the grid setting for
future  use."
  
  (or (buffer-file-name)
      (format "%s:%s" (buffer-name) major-mode)))

(defun emacsvox-gridtext-vector-region (start end grid)
  "Return the rows between START and END split at GRID separators.
GRID lists character positions from one on each line.  Omit the
separators and keep the remaining text of short rows in its column."
  (unless (proper-list-p grid)
    (user-error "Specify a list of separator positions such as (4 11)"))
  (let ((previous 0))
    (dolist (position grid)
      (unless (and (integerp position) (> position previous))
        (user-error "Use increasing positive separator positions such as (4 11)"))
      (setq previous position)))
  (save-excursion
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      (let ((columns (1+ (length grid))) rows)
        (while (not (eobp))
          (let* ((line (emacsvox-table-ui--view-text (point) (pos-eol)))
                 (size (length line)) (from 0) (column 0)
                 (row (make-vector columns "")))
            (dolist (position grid)
              (let ((to (min (1- position) size)))
                (aset row column (substring line from to))
                (setq from (min position size) column (1+ column))))
            (aset row column (substring line from))
            (push row rows))
          (forward-line 1))
        (vconcat (nreverse rows))))))

;;;   persistent store 

(defvar emacsvox-gridtext-table (make-hash-table :test 'equal)
  "Stores grid settings.")

(defun emacsvox-gridtext-set (key grid)
  "Map grid to key."
  
  (setf (gethash key emacsvox-gridtext-table) grid))

(defun emacsvox-gridtext-get (key)
  "Lookup key and return corresponding grid. "
  
  (gethash key emacsvox-gridtext-table))

;;;###autoload
(defun emacsvox-gridtext-load (file)
  "Load grid settings from FILE.
Choose a file you trust.  This command loads it as Emacs Lisp."
  (interactive
   (list
    (read-file-name "Load grid settings  from file: "
                    emacsvox-user-directory
                    ".gridtext")))
  (condition-case nil
      (progn
        (load
         (expand-file-name  file emacsvox-user-directory)))
    (error (message "Error loading resources from %s "
                    file))))

;;;###autoload
(defun emacsvox-gridtext-save (file)
  "Save out grid settings."
  (interactive
   (list
    (read-file-name "Save gridtext settings  to file: "
                    emacsvox-user-directory
                    ".gridtext")))
  (emacsvox-table-ui--save-settings 'emacsvox-gridtext-table file))

;;;  interactive commands

;;;###autoload
(defun emacsvox-gridtext-apply (start end grid)
  "Browse the region from START to END as a table using GRID.
Enter separator positions in increasing order, counting characters
from one on each line.  For example, (4 11) skips characters 4 and
11 and creates three columns.  Use () for a single column."
  (interactive
   (let ((grid (emacsvox-gridtext-get (emacsvox-gridtext-generate-key))))
     (list (region-beginning) (region-end)
           (read-minibuffer
            "Separator positions, counting from 1, for example (4 11): "
            (and grid (prin1-to-string grid))))))
  (let* ((rows (emacsvox-gridtext-vector-region start end grid))
         (source (current-buffer))
         (key (emacsvox-gridtext-generate-key)))
    (when (zerop (length rows)) (user-error "Select text to browse as a table"))
    (prog1 (emacsvox-table-ui--display
            (emacsvox-table-make-table rows)
            (format "*%s-grid*" (buffer-name)) (cons 'grid source))
      (with-current-buffer source (emacsvox-gridtext-set key grid))
      (when (ems-interactive-p 'emacsvox-gridtext-apply)
        (emacsvox-icon 'open-object)))))

;;;   keymaps 
(defvar emacsvox-gridtext-keymap nil
  "Prefix keymap used by gridtext.")
;;;###autoload
(define-prefix-command  'emacsvox-gridtext 'emacsvox-gridtext-keymap)
;;;###autoload
(define-key emacsvox-gridtext-keymap "a" 'emacsvox-gridtext-apply)
;;;###autoload
(define-key emacsvox-gridtext-keymap "l"
            'emacsvox-gridtext-load)
;;;###autoload
(define-key emacsvox-gridtext-keymap "s" 'emacsvox-gridtext-save)

(provide 'emacsvox-gridtext)

;;; emacsvox-gridtext.el ends here
