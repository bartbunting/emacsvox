;;; emacsvox-table-ui.el --- Table Navigation UI  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Table UI ,  Visual layout gives structure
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
;; User interface to tables
;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-table)
(defvar emacsvox-table-speak-column-filter)
(defvar emacsvox-table-speak-row-filter)
(defvar major-mode)

;;;  requires
(eval-when-compile (require 'cl-lib))
(eval-when-compile
  (require 'derived))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)
(require 'emacsvox-table)
(require 'emacsvox-table-reader)
(require 'emacsvox-aural-submission)

(declare-function emacsvox--save-generated-settings "emacsvox-speak"
                  (file generate))

;;;   emacsvox table mode

(defvar-local emacsvox-table-speak-element
  'emacsvox-table-speak-current-element
  "Function to call when automatically speaking table elements.")

;; emacsvox-table-submap makes these available globally.
;; Forward declaration

(define-derived-mode  emacsvox-table-mode  special-mode
  "Table Navigation On The Emacsvox Audio Desktop"
  "Major mode for browsing tables.
Table mode is designed to allow speech users to browse tabular
data with full contextual feedback while retaining all the power
of the two-dimensional spatial layout of tables.

Up/Down and Control-Meta-Up/Down move by logical row and speak the whole
row.  Control-Meta-Left/Right and TAB/Shift-TAB move by cell.  Plain
Left/Right and C-b/C-f move by character.  RET or SPC reads the cell;
r reads the row and c reads the column.  Use . for coordinates and =
for dimensions.  The first row supplies column titles.

Use w or k k to copy a cell, k r to copy a row, k c to copy a column,
and K to copy the whole table to the table clipboard.  Use a to change
titles and data order with the shared reader preferences.

Search with s, R (row), C (column), or h (headers).  Use # to sort on
the current column, M-< and M-> for the top and bottom, and j to jump
to zero-based model coordinates.  q closes the view.

Row and column filters remain on f and g; a prefix argument requests a
new filter.  Filters use zero-based model indexes, including the header
row.  For example, (1 2 3) reads those three columns in a row filter.
Strings in the list add labels.  M-l and M-s load and save filters.

Full List Of Keybindings:
\\{emacsvox-table-mode-map}"
  (set (make-local-variable 'voice-lock-mode) t)
  (setq-local emacsvox-table-reader--adapter
              '(emacsvox-table-mode emacsvox-table-ui--snapshot
                                    emacsvox-table-ui--submit))
  (setq-local emacsvox-table-speak-element #'emacsvox-table-reader-speak-cell)
  (add-hook 'pre-command-hook #'emacsvox-table-ui--sync-point nil t)
  (add-hook 'post-command-hook #'emacsvox-table-ui--sync-point nil t)
  (set-buffer-modified-p nil)
  (setq buffer-undo-list  t)
  (setq buffer-read-only t)
  (when (ems-interactive-p 'emacsvox-table-mode)
    (emacsvox-speak--destination 'select-object)))

(cl-loop
 for binding in
 '(
   ("M-l" emacsvox-table-ui-filter-load)
   ("M-s" emacsvox-table-ui-filter-save)
   ("S-<tab>" emacsvox-table-previous-column)
   ("#" emacsvox-table-sort-on-current-column)
   ("." emacsvox-table-speak-coordinates)
   ("," emacsvox-table-find-csv-file)
   ("v" emacsvox-table-view-csv-buffer)
   ("<down>" emacsvox-table-next-row)
   ("<left>" emacsvox-table-previous-column)
   ("<right>" emacsvox-table-next-column)
   ("<up>"  emacsvox-table-previous-row)
   ("=" emacsvox-table-speak-dimensions)
   ("<" emacsvox-table-goto-left)
   (">" emacsvox-table-goto-right)
   ("M-<" emacsvox-table-goto-top)
   ("M->" emacsvox-table-goto-bottom)
   ("A" emacsvox-table-goto-left)
   ("B" emacsvox-table-goto-bottom)
   ("C" emacsvox-table-search-column)
   ("C-b" emacsvox-table-previous-column)
   ("C-f" emacsvox-table-next-column)
   ("C-n" emacsvox-table-next-row)
   ("C-p" emacsvox-table-previous-row)
   ("E" emacsvox-table-goto-right)
   ("R" emacsvox-table-search-row)
   ("SPC" emacsvox-table-speak-current-element)
   ("T" emacsvox-table-goto-top)
   ("TAB" emacsvox-table-next-column)
   ("a" emacsvox-table-select-automatic-speaking-method)
   ("b" emacsvox-table-speak-both-headers-and-element)
   ("c" emacsvox-table-speak-column-header-and-element)
   ("f" emacsvox-table-speak-row-filtered)
   ("g" emacsvox-table-speak-column-filtered)
   ("h" emacsvox-table-search-headers)
   ("j" emacsvox-table-goto)
   ("k" emacsvox-table-copy-to-clipboard)
   ("n" emacsvox-table-next-row)
   ("p" emacsvox-table-previous-row)
   ("q" quit-window)
   ("Q" emacsvox-kill-buffer-quietly)
   ("r" emacsvox-table-speak-row-header-and-element)
   ("s" emacsvox-table-search)
   ("w" emacsvox-table-copy-current-element-to-kill-ring)
   ("x" emacsvox-table-copy-current-element-to-register)
   )
 do
 (emacsvox-keymap-update emacsvox-table-submap binding))

;; The speech prefix retains its established commands.  The browser has a
;; separate map so displaced local bindings do not survive as aliases.
(let ((map emacsvox-table-mode-map)
      (copy (make-sparse-keymap)))
  (dolist (binding
           '(("<up>" . emacsvox-table-ui-previous-row)
             ("<down>" . emacsvox-table-ui-next-row)
             ("C-p" . emacsvox-table-ui-previous-row)
             ("C-n" . emacsvox-table-ui-next-row)
             ("C-M-<up>" . emacsvox-table-ui-previous-row)
             ("C-M-<down>" . emacsvox-table-ui-next-row)
             ("C-M-<left>" . emacsvox-table-ui-previous-column)
             ("C-M-<right>" . emacsvox-table-ui-next-column)
             ("<left>" . left-char) ("<right>" . right-char)
             ("C-b" . backward-char) ("C-f" . forward-char)
             ("TAB" . emacsvox-table-ui-next-column)
             ("<backtab>" . emacsvox-table-ui-previous-column)
             ("S-<tab>" . emacsvox-table-ui-previous-column)
             ("RET" . emacsvox-table-reader-speak-cell)
             ("SPC" . emacsvox-table-reader-speak-cell)
             ("r" . emacsvox-table-reader-speak-row)
             ("c" . emacsvox-table-reader-speak-column)
             ("." . emacsvox-table-reader-speak-context)
             ("=" . emacsvox-table-reader-speak-dimensions)
             ("a" . emacsvox-table-reader-select-speaking-method)
             ("w" . emacsvox-table-reader-copy-cell)
             ("K" . emacsvox-table-copy-to-clipboard)
             ("x" . emacsvox-table-copy-current-element-to-register)
             ("s" . emacsvox-table-search)
             ("R" . emacsvox-table-search-row)
             ("C" . emacsvox-table-search-column)
             ("h" . emacsvox-table-search-headers)
             ("f" . emacsvox-table-speak-row-filtered)
             ("g" . emacsvox-table-speak-column-filtered)
             ("M-l" . emacsvox-table-ui-filter-load)
             ("M-s" . emacsvox-table-ui-filter-save)
             ("#" . emacsvox-table-sort-on-current-column)
             ("j" . emacsvox-table-goto)
             ("M-<" . emacsvox-table-goto-top)
             ("M->" . emacsvox-table-goto-bottom)
             ("," . emacsvox-table-find-csv-file)
             ("v" . emacsvox-table-view-csv-buffer)
             ("q" . quit-window)
             ("Q" . emacsvox-kill-buffer-quietly)))
    (define-key map (kbd (car binding)) (cdr binding)))
  (define-key copy "k" #'emacsvox-table-reader-copy-cell)
  (define-key copy "r" #'emacsvox-table-reader-copy-row)
  (define-key copy "c" #'emacsvox-table-reader-copy-column)
  (define-key map "k" copy))

(defvar-local emacsvox-table-ui--rows nil
  "Logical string rows for the current read-only browser view.")

(defvar-local emacsvox-table-ui--spans nil
  "Vector of displayed rows, each a list of cell bounds without separators.")

(defvar-local emacsvox-table-ui--render-tick nil
  "Character change tick when the table was rendered.")

(defun emacsvox-table-ui--sync-point ()
  "Keep the table model at the logical cell containing point.
At end of buffer, retain the last cell.  Embedded newlines belong to their
cell, not to an additional logical row."
  (when (and (bound-and-true-p emacsvox-table) (< (point-min) (point-max)))
    (let* ((position (min (point) (1- (point-max))))
           (row (get-text-property position 'row))
           (column (get-text-property position 'column)))
      (when (and (integerp row) (integerp column))
        (emacsvox-table-goto-cell emacsvox-table row column)))))

(defun emacsvox-table-ui--current-spans ()
  "Return the displayed cell bounds if the view still has its original text."
  (when (eq emacsvox-table-ui--render-tick (buffer-chars-modified-tick))
    emacsvox-table-ui--spans))

(defun emacsvox-table-ui--snapshot ()
  "Return a shared-reader cell from the browser's logical data."
  (emacsvox-table-ui--sync-point)
  (let* ((row (emacsvox-table-current-row emacsvox-table))
         (column (emacsvox-table-current-column emacsvox-table))
         (values (nth row emacsvox-table-ui--rows))
         (headers (emacsvox-table-column-header emacsvox-table))
         (spans (emacsvox-table-ui--current-spans)))
    (list :data (nth column values) :rows emacsvox-table-ui--rows
          :source-spans spans :source-clean (and spans #'identity)
          :row-title (car values)
          :column-title (and headers (nth column (car emacsvox-table-ui--rows)))
          :row-index row :column-index column :column-titles-p (and headers t)
          :row-count (emacsvox-table-num-rows emacsvox-table)
          :column-count (emacsvox-table-num-columns emacsvox-table))))

(defun emacsvox-table-ui--submit (text occasion presentation icon)
  "Present TEXT once for browser OCCASION, PRESENTATION and ICON."
  (emacsvox-table-reader--submit-source
   text 'table-ui
   (append (when (eq presentation 'cell) '(:role field))
           (list :events (list (if (eq occasion 'state-change)
                                   'state-changed 'focus-entered))))
   occasion icon 'main))

(defun emacsvox-table-ui--move (rows columns)
  "Move by logical ROWS and COLUMNS, reporting boundaries without leaving."
  (emacsvox-table-ui--sync-point)
  (let* ((current (emacsvox-table-current-row emacsvox-table))
         (last (1- (emacsvox-table-num-rows emacsvox-table)))
         (row (emacsvox-table-reader--bounded-row current (+ current rows) last))
         (column (+ columns (emacsvox-table-current-column emacsvox-table)))
         (boundary (cond ((< row 0) "Top of table.")
                         ((> row last)
                          "Bottom of table.")
                         ((< column 0) "Left edge of table.")
                         ((>= column (emacsvox-table-num-columns emacsvox-table))
                          "Right edge of table."))))
    (if boundary
        (emacsvox-table-ui--submit boundary 'navigation 'context 'warn-user)
      (emacsvox-table-goto-cell emacsvox-table row column)
      (emacsvox-table-synchronize-display)
      (emacsvox-table-ui--submit
       (funcall (if (zerop rows) #'emacsvox-table-reader--cell-speech
                  #'emacsvox-table-reader--row-speech)
                (emacsvox-table-ui--snapshot))
       'navigation (if (zerop rows) 'cell 'row) 'item))))

(defun emacsvox-table-ui-next-row (&optional count)
  "Move COUNT logical rows down and read the entire row."
  (interactive "p")
  (emacsvox-table-ui--move (or count 1) 0))

(defun emacsvox-table-ui-previous-row (&optional count)
  "Move COUNT logical rows up and read the entire row."
  (interactive "p")
  (emacsvox-table-ui--move (- (or count 1)) 0))

(defun emacsvox-table-ui-next-column (&optional count)
  "Move COUNT cells right and read the entire cell."
  (interactive "p")
  (emacsvox-table-ui--move 0 (or count 1)))

(defun emacsvox-table-ui-previous-column (&optional count)
  "Move COUNT cells left and read the entire cell."
  (interactive "p")
  (emacsvox-table-ui--move 0 (- (or count 1))))

;;;   speaking current entry

(defun emacsvox-table-synchronize-display ()
  "Bring visual display in sync with internal representation"
  
  (let ((row (emacsvox-table-current-row emacsvox-table))
        (column (emacsvox-table-current-column emacsvox-table))
        (width (frame-width)))
    (when-let* ((span (nth column (aref emacsvox-table-ui--spans row))))
      (goto-char (car span)))
    (scroll-left (- (current-column)
                    (+ (/ width  2)
                       (window-hscroll))))))

(defun  emacsvox-table-speak-coordinates ()
  "Speak current table coordinates."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (message "Row %s Column %s"
           (emacsvox-table-current-row emacsvox-table)
           (emacsvox-table-current-column emacsvox-table)))

(defun  emacsvox-table-speak-dimensions ()
  "Speak current table dimensions."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (message "%s by %s table"
           (emacsvox-table-num-rows emacsvox-table)
           (emacsvox-table-num-columns emacsvox-table)))

(defun emacsvox-table-ui--display-cell (row column)
  "Keep the live marks of ROW and COLUMN in a separate displayed value.
The echo area and filter output have their own visibility."
  (let ((value (format "%s"
                       (emacsvox-table-this-element emacsvox-table row column))))
    (if-let* ((spans (emacsvox-table-ui--current-spans))
              (span (nth column (aref spans row))))
        (save-restriction
          (widen)
          (emacsvox-table-ui--transfer-value
           value (emacsvox-table-ui--view-text (car span) (cdr span))))
      value)))

(defun emacsvox-table-ui--display-heading (column)
  "Return the displayed heading or the generated label for COLUMN."
  (if (emacsvox-table-column-header emacsvox-table)
      (emacsvox-table-ui--display-cell 0 column)
    (emacsvox-table-column-header-element emacsvox-table column)))

(defun emacsvox-table-ui--read-with-headers (both)
  "Read the row header and value in place, adding the column header if BOTH."
  (let* ((cell (emacsvox-table-ui--snapshot))
         (row (plist-get cell :row-index))
         (column (plist-get cell :column-index))
         (row-name (emacsvox-table-reader--spoken-value
                    cell row 0 (plist-get cell :row-title) 'italic))
         (column-name
          (when both
            (if (plist-get cell :column-titles-p)
                (emacsvox-table-reader--spoken-value
                 cell 0 column (plist-get cell :column-title) 'bold)
              (emacsvox-table-ui--display-heading column))))
         (data (emacsvox-table-reader--spoken-value
                cell row column (plist-get cell :data))))
    (emacsvox-table-ui--submit
     (string-join
      (delq nil (list (propertize row-name 'face 'italic)
                      (and both (propertize column-name 'face 'bold)) data))
      " ")
     'inspection 'cell nil)))

(defun emacsvox-table-speak-current-element ()
  "Speak current table element"
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (message "%s"
           (emacsvox-table-ui--display-cell
            (emacsvox-table-current-row emacsvox-table)
            (emacsvox-table-current-column emacsvox-table))))

(defun emacsvox-table-speak-row-header-and-element ()
  "Speak  row header and table element"
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (emacsvox-table-ui--read-with-headers nil))

(defun emacsvox-table-speak-column-header-and-element ()
  "Speak  column header and table element"
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (let* ((row (emacsvox-table-current-row emacsvox-table))
         (column (emacsvox-table-current-column emacsvox-table))
         (head (emacsvox-table-ui--display-heading column))
         (content (string-trim
                   (concat (propertize head 'face 'italic) " "
                           (emacsvox-table-ui--display-cell row column)))))
    (cond
     ((zerop (length content))
      (emacsvox-table-ui--submit "blank" 'inspection 'cell 'table-blank))
     (t (message "%s" content)))))

(defun emacsvox-table-speak-both-headers-and-element ()
  "Speak  both row and column header and table element"
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (emacsvox-table-ui--read-with-headers t))

(defun emacsvox-table-get-entry-with-headers  (row column
                                                   &optional
                                                   row-head-p
                                                   col-head-p)
  "Return table element. Optional args specify  if we return any headers."
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (let ((col-head nil)
        (row-head nil))
    (when row-head-p
      (setq row-head (emacsvox-table-ui--display-cell row 0))
      (put-text-property 0 (length row-head)
                         'face 'italic row-head))
    (when  col-head-p
      (setq col-head (emacsvox-table-ui--display-heading column))
      (put-text-property
       0 (length col-head)
       'face 'bold col-head))
    (concat
     row-head " " col-head " "
     " " (emacsvox-table-ui--display-cell row column))))

(defvar emacsvox-table-speak-row-filter nil
  "Template specifying how a row is filtered before it is spoken.")

(make-variable-buffer-local 'emacsvox-table-speak-row-filter)

(defun emacsvox-table-ui--format-cell (formatter cell)
  "Keep speech marks when FORMATTER changes CELL for a table filter."
  (let ((text (condition-case nil
                  (funcall formatter (copy-sequence cell))
                (error (user-error "The table filter could not format this cell")))))
    (unless (stringp text)
      (user-error "A table filter must return text"))
    (emacsvox-table-ui--protected-value text cell)))

(defun emacsvox-table-ui--protected-value (text source)
  "Restore marks on TEXT after formatting or reading SOURCE."
  ;; A change of case can keep the original offsets.  An arbitrary
  ;; rewrite can move or repeat a marked or muted part of the source.
  (if (and (= (length text) (length source)) (string-equal-ignore-case text source))
      (emacsvox-table-ui--transfer-value text (emacsvox--plain-yank-choice source))
    (let ((safe (emacsvox--filter-kill 0 (length source) (lambda () text) source)))
      (if (cl-some (lambda (span)
                     (emacsvox-aural-voice-inaudible-p
                      (plist-get (nth 2 span) 'personality)))
                   (object-intervals source))
          (propertize safe 'personality 'inaudible)
        safe))))

(defun emacsvox-table-ui--filter-token (token column-p)
  "Return a label or one cell for TOKEN, using row indexes for COLUMN-P."
  (if (stringp token) token
    (let* ((formatter (and (consp token) (symbolp (car token))
                           (functionp (car token)) (car token)))
           (args (if formatter (cdr token) token))
           (index (if (and formatter (consp args) (null (cdr args)))
                      (car args) args))
           (row (emacsvox-table-current-row emacsvox-table))
           (column (emacsvox-table-current-column emacsvox-table)))
      (cond
       ((integerp index)
        (if column-p (setq row index) (setq column index)))
       ((and (proper-list-p index) (= (length index) 2)
             (integerp (car index)) (integerp (cadr index)))
        (setq row (car index) column (cadr index)))
       (t (user-error "Use a label, an index or a pair of table coordinates")))
      (let ((rows (emacsvox-table-num-rows emacsvox-table))
            (columns (emacsvox-table-num-columns emacsvox-table)))
        (unless (and (< -1 row rows) (< -1 column columns))
          (user-error "Table coordinates must be within rows 0–%d and columns 0–%d"
                      (1- rows) (1- columns))))
      (let* ((cell (emacsvox-table-get-entry-with-headers row column))
             (text (if formatter (emacsvox-table-ui--format-cell formatter cell) cell)))
        (if (and column-p (not formatter)) text
          (propertize text 'face 'bold))))))

(defun emacsvox-table-handle-row-filter-token (token)
  "Handle one TOKEN in a row filter."
  (emacsvox-table-ui--filter-token token nil))

(defvar emacsvox-replace--value-depth)

(defun emacsvox-table-ui--filter-label (label literal)
  "Restore each mark on LABEL from its LITERAL, including escaped quotes."
  (let ((quoted (emacsvox--quoted-choice label)))
    (emacsvox-table-ui--protected-value
     label
     (if (not (string-suffix-p quoted literal)) literal
       (replace-regexp-in-string
        "\\\\[\"\\\\]"
        (lambda (pair)
          (emacsvox-table-ui--protected-value (substring pair 1) pair))
        (substring literal (- 1 (length quoted)) -1) t t)))))

(defun emacsvox-table-ui--read-filter (prompt initial)
  "Read one filter at PROMPT with quoted labels from INITIAL."
  (let* ((default (if (and initial (proper-list-p initial))
                      (concat "(" (mapconcat #'emacsvox--quoted-choice initial " ") ")")
                    "("))
         (emacsvox-replace--value-depth (1+ (minibuffer-depth)))
         (input (read-string prompt default))
         (parsed (condition-case nil (read-from-string input) (error nil)))
         (tokens (car parsed)))
    (unless (and parsed (proper-list-p tokens)
                 (string-blank-p (substring input (cdr parsed))))
      (user-error "Enter a list of table indexes and quoted labels"))
    (if (not (object-intervals input)) tokens
      ;; Use the reader's end positions.  Identical labels can have
      ;; different voices or marks, and a comment can contain either.
      (let ((offset (when (string-match (rx string-start (* space) "(") input)
                      (match-end 0))))
        (mapcar
         (lambda (token)
           (let ((start offset))
             (setq offset (and start (ignore-errors (cdr (read-from-string input start)))))
             (if (not (stringp token)) token
               (if offset (emacsvox-table-ui--filter-label token (substring input start offset))
                 (emacsvox-table-ui--protected-value token input)))))
         tokens)))))

(defun emacsvox-table-ui--filtered (column-p prefix)
  "Read a filtered row or, for COLUMN-P, a column.  PREFIX edits the filter."
  (let* ((key (emacsvox-table-ui-generate-key))
         ;; Keep the original string keys for saved row filters.
         (key (if column-p (vector 'column key) key))
         (current (if column-p emacsvox-table-speak-column-filter
                    emacsvox-table-speak-row-filter))
         (edit (or prefix (not (and current (proper-list-p current)))))
         (filter (if edit
                     (emacsvox-table-ui--read-filter
                      (if column-p "Specify column filter as a list: "
                        "Specify row filter as a list: ")
                      (or current (emacsvox-table-ui-filter-get key)))
                   current))
         (text (mapconcat (if column-p #'emacsvox-table-handle-column-filter-token
                            #'emacsvox-table-handle-row-filter-token)
                          filter " ")))
    ;; A malformed filter must not replace the last working one.
    (when edit
      (if column-p (setq emacsvox-table-speak-column-filter filter)
        (setq emacsvox-table-speak-row-filter filter))
      (emacsvox-table-ui-filter-set key filter))
    (message "%s" text)))

(defun emacsvox-table-speak-row-filtered (&optional prefix)
  "Read the filtered row.  With PREFIX, edit its filter first."
  (interactive "P")
  (emacsvox-table-ui--filtered nil prefix))

(defvar emacsvox-table-speak-column-filter nil
  "Template specifying how a column is filtered before it is spoken.")

(make-variable-buffer-local 'emacsvox-table-speak-column-filter)

(defun emacsvox-table-handle-column-filter-token (token)
  "Handle one TOKEN in a column filter."
  (emacsvox-table-ui--filter-token token t))

(defun emacsvox-table-speak-column-filtered (&optional prefix)
  "Read the filtered column.  With PREFIX, edit its filter first."
  (interactive "P")
  (emacsvox-table-ui--filtered t prefix))

;;;   what to do when point moves

(defun emacsvox-table-point-motion-hook (old new)
  "Bring internal representation in sync with visual display"
  
  (condition-case nil
      (emacsvox-table-goto-cell
       emacsvox-table
       (get-text-property new 'row)
       (get-text-property new 'column))
    (error nil))
  (push-mark old t))

;;;   opening a file of table data

;;;  csv helpers:

(defun ems-csv-forward-field ()
  "Skip forward over one field."
  (skip-syntax-forward " ")
  (if (and (following-char) (eq (following-char) ?\"))
      (forward-sexp)
    (skip-chars-forward "^,\n")))

(defun ems-csv-backward-field ()
  "Skip backward over one field."
  (skip-syntax-backward " ")
  (if (eq (preceding-char) ?\")
      (backward-sexp)
    (skip-chars-backward "^,\n")))

;;;###autoload
(defvar-local emacsvox-table-ui--result nil
  "Source and character modification tick of this generated table.")

(defvar-local emacsvox-table-ui--title nil
  "Generated title with marks retained from the source.")

(defun emacsvox-table-ui--prepare-title (name)
  "Keep the source title's marks on NAME during table review."
  (when emacsvox-table-ui--title
    (if (not (equal emacsvox-table-ui--title name))
        (setq emacsvox-table-ui--title nil)
      (let* ((previous (car emacsvox-aural--protected-source-name))
             (title (if (equal previous name)
                        (emacsvox-table-ui--transfer-value emacsvox-table-ui--title previous)
                      emacsvox-table-ui--title)))
        (setq emacsvox-aural--protected-source-name
              (cons title (substring-no-properties (emacsvox-aural--feedback-copy title))))))))

(defun emacsvox-table-ui--remember-title (name)
  "Retain marks on NAME, including when Emacs appended a unique suffix."
  (when (and (object-intervals name) (string-prefix-p name (buffer-name)))
    (setq emacsvox-table-ui--title
          (concat (emacsvox--plain-yank-choice name) (substring (buffer-name) (length name))))
    (add-function :after (local 'emacsvox-aural--prepare-source-name-function)
                  #'emacsvox-table-ui--prepare-title)))

(declare-function emacsvox-speak--destination "emacsvox-speak-status" (icon &optional all))
(defvar emacsvox-speak-messages)

(defun emacsvox-table-ui--display (table name source)
  "Display TABLE under NAME, reusing only an untouched result for SOURCE."
  (let* ((old (get-buffer name))
         (reuse
          (and old
               (with-current-buffer old
                 (and (eq major-mode 'emacsvox-table-mode)
                      (equal emacsvox-table-ui--result
                             (cons source (buffer-chars-modified-tick)))
                      (not buffer-file-name)
                      (not (buffer-modified-p))
                      (not (buffer-narrowed-p))))))
         (buffer (if reuse old
                   (get-buffer-create (generate-new-buffer-name name)))))
    (prog1 (emacsvox-table-prepare-table-buffer table buffer)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (setq emacsvox-table-ui--result
                (cons source (buffer-chars-modified-tick)))
          (set-buffer-modified-p nil)
          (emacsvox-table-ui--remember-title name)
          (when (and (eq buffer (window-buffer)) (not (eq (car-safe source) 'sorted)))
            (emacsvox-speak--destination
             (if (memq (car-safe source) '(csv grid)) 'open-object 'select-object))))))))

(defun emacsvox-table-prepare-table-buffer (table buffer)
  "Prepare tabular data."
  
  (with-current-buffer buffer
    (emacsvox-table-mode)
    (let ((i 0)
          (j 0)
          spans
          (count 0)
          (row-start 1)
          (column-start 1)
          (inhibit-read-only t))
      (setq truncate-lines t)
      (setq buffer-undo-list  t)
      (erase-buffer)
      (set (make-local-variable 'emacsvox-table) table)
      (setq emacsvox-table-ui--rows
            (mapcar (lambda (row) (mapcar (lambda (value) (format "%s" value)) row))
                    (emacsvox-table-elements table)))
      (setq emacsvox-table-ui--spans
            (make-vector (emacsvox-table-num-rows table) nil))
      (setq count (1-  (emacsvox-table-num-columns table)))
      (cl-loop
       for row across (emacsvox-table-elements table) do
       (cl-loop
        for _element across row do
        (insert
         (format "%s%s"
                 (emacsvox-table-this-element table i j)
                 (if (=  j count)
                     "\n"
                   "\t")))
        (push (cons column-start (1- (point))) spans)
        (put-text-property column-start (point)
                           'column j)
        (setq column-start (point))
        (cl-incf j))
       (aset emacsvox-table-ui--spans i (nreverse spans))
       (setq spans nil)
       (setq j 0)
       (put-text-property row-start (point) 'row i)
       (setq row-start (point))
       (cl-incf i))
      (setq emacsvox-table-ui--render-tick (buffer-chars-modified-tick))))
  (switch-to-buffer buffer)
  (emacsvox-table-goto-cell emacsvox-table 0 0)
  (emacsvox-table-synchronize-display)
  (setq truncate-lines t)
  (let ((emacsvox-speak-messages nil))
    (message "Use Emacsvox Table UI to browse this table.")))

;;;###autoload
(defun emacsvox-table-find-file (filename)
  "Open a file containing table data and display it in table mode.
emacsvox table mode is designed to let you browse tabular data using
all the power of the two-dimensional spatial layout while giving you
sufficient contextual information.  The etc/tables subdirectory of the
emacsvox distribution contains some sample tables --these are the
CalTrain schedules.  Execute command `describe-mode' bound to
\\[describe-mode] in a buffer that is in emacsvox table mode to read
the documentation on the table browser."
  (interactive "FEnter filename containing table data: ")
  
  (let* ((existing (find-buffer-visiting filename))
         (elements
          (if existing
              (with-current-buffer existing
                (save-excursion
                  (save-restriction
                    (widen)
                    (goto-char (point-min))
                    (read (current-buffer)))))
            (with-temp-buffer
              (insert-file-contents filename)
              (read (current-buffer)))))
         (table (emacsvox-table-make-table elements)))
    (emacsvox-table-ui--display
     table (format "*%s*" (file-name-nondirectory filename))
     (cons 'file (expand-file-name filename)))))

(defun ems-csv-get-fields ()
  "Return list of fields on this line."
  (let ((fields nil)
        (this-field nil)
        (start (line-beginning-position)))
    (goto-char start)
    (while (not (eolp))
      (ems-csv-forward-field)
      (setq this-field
            (cond
             ((= (preceding-char) ?\")
              (buffer-substring-no-properties  start (point)))
             (t (buffer-substring-no-properties start  (point)))))
      (push this-field fields)
      (when(and (char-after) (= (char-after) ?,))
        (forward-char 1))
      (setq start (point)))
    (when (= (preceding-char) ?,)
      (push "" fields))
    (nreverse fields)))

;;;###autoload
(defun emacsvox-table-find-csv-file (filename)
  "Process a csv (comma separated values) file.
The processed data is presented using Emacsvox table navigation.
An already visited source buffer and any unsaved edits are preserved."
  (interactive "FFind CSV file: ")
  (let* ((existing (get-file-buffer filename))
         (buffer (find-file-noselect filename)))
    (unwind-protect
        (emacsvox-table-view-csv-buffer buffer)
      (when (and (not existing) (buffer-live-p buffer)
                 (not (buffer-modified-p buffer)))
        (kill-buffer buffer)))))

(defun emacsvox-table-ui--view-text (start end)
  "Copy START to END for display, keeping explicit voices and redaction.
Capture marked overlays while the source is available.  The new view
controls its own folds, highlighting and key bindings."
  (emacsvox--plain-yank-choice
   (emacsvox--filter-kill start end (lambda () (buffer-substring start end)))))

(defun emacsvox-table-ui--csv-quote (source offset)
  "Decode a doubled quote in SOURCE at OFFSET with marks from either half."
  (let* ((decoded (substring source offset (1+ offset)))
         (voice (get-text-property (1+ offset) 'personality source)))
    (when (and voice (or (eq voice 'inaudible)
                         (not (get-text-property 0 'personality decoded))))
      (put-text-property 0 1 'personality voice decoded))
    (when (get-text-property (1+ offset)
                             'emacsvox-aural--password-source source)
      (put-text-property 0 1 'emacsvox-aural--password-source t decoded))
    decoded))

(defun emacsvox-table-ui--csv-records ()
  "Return accessible CSV records as a vector of field vectors.
Decode quoted fields and doubled quotes, retaining embedded line breaks.
Ignore blank records outside quoted fields.  Reject malformed quoting and
empty input without changing source text, point, or the modified state."
  (save-excursion
    (goto-char (point-min))
    (let* ((base (point))
           (source (emacsvox-table-ui--view-text base (point-max)))
           (start 0) records fields pieces state record-present)
      (cl-labels
          ((finish-field (end)
             (when (eq state 'closed) (cl-decf end))
             (let ((part (substring source start end)))
               (when pieces
                 (setq part (apply #'concat (nreverse (cons part pieces)))))
               (push part fields))
             (setq pieces nil state nil start (- (point) base)))
           (finish-record (end)
             (finish-field end)
             (when record-present (push (vconcat (nreverse fields)) records))
             (setq fields nil record-present nil)))
        (while (not (eobp))
          (let ((offset (- (point) base)) (character (char-after)))
            (forward-char)
            (cond
             ((eq state 'quoted)
              (when (= character ?\")
                (if (eq (char-after) ?\")
                    (progn
                      (push (substring source start offset) pieces)
                      (push (emacsvox-table-ui--csv-quote source offset) pieces)
                      (forward-char)
                      (setq start (+ offset 2)))
                  (setq state 'closed))))
             ((= character ?,)
              (setq record-present t)
              (finish-field offset))
             ((memq character '(?\n ?\r))
              (when (and (= character ?\r) (eq (char-after) ?\n))
                (forward-char))
              (finish-record offset))
             ((eq state 'closed)
              (user-error "Unexpected character after quoted CSV field at line %d"
                          (line-number-at-pos)))
             ((= character ?\")
              (when (> offset start)
                (user-error "Unexpected quote in CSV field at line %d"
                            (line-number-at-pos)))
              (setq state 'quoted record-present t start (1+ offset)))
             ((not (memq character '(?\s ?\t)))
              (setq record-present t)))))
        (when (eq state 'quoted)
          (user-error "Unterminated quoted CSV field"))
        (when record-present (finish-record (- (point) base))))
      (unless records (user-error "No CSV records to browse"))
      (vconcat (nreverse records)))))

;;;###autoload
(defun emacsvox-table-view-csv-buffer (&optional buffer-name)
  "Browse CSV data from BUFFER-NAME, or the current buffer.
Quoted commas, doubled quotes and multiline fields remain logical cells.
The source buffer is preserved."
  (interactive)
  (let* ((source (get-buffer (or buffer-name (current-buffer))))
         (table (with-current-buffer source
                  (emacsvox-table-make-table
                   (emacsvox-table-ui--csv-records)))))
    (emacsvox-table-ui--display
     table (format "*%s-table*" (emacsvox-aural--spoken-buffer-name source))
     (cons 'csv (or (buffer-file-name source) source)))))

(defvar url-http-response-status)
(defvar url-http-end-of-headers)

(defun emacsvox-table-render-csv-url (status result-buffer)
  "Check retrieval STATUS and display the CSV body in RESULT-BUFFER."
  (if (or (plist-get status :error)
          (and (numberp (bound-and-true-p url-http-response-status))
               (>= url-http-response-status 400)))
      (message "Could not retrieve CSV data")
    (let* ((body
            (save-excursion
              (goto-char (point-min))
              (unless (or (eq (bound-and-true-p url-http-end-of-headers) 0)
                          (re-search-forward "^\r?\n" nil t))
                (user-error "No CSV response body"))
              (emacsvox-table-ui--view-text (point) (point-max))))
           (table
            (with-temp-buffer
              (let ((decoded (decode-coding-string body 'utf-8)))
                (insert (if (object-intervals body)
                            (emacsvox-table-ui--protected-value decoded body)
                          decoded)))
              (emacsvox-table-make-table (emacsvox-table-ui--csv-records)))))
      (emacsvox-table-ui--display table result-buffer (cons 'csv (current-buffer))))))

;;;###autoload
(defun emacsvox-table-view-csv-url (url &optional buffer-name)
  "Browse CSV data from URL in BUFFER-NAME or a new CSV Data Table."
  (interactive "sURL: ")
  (url-retrieve url #'emacsvox-table-render-csv-url
                (list (if (and (stringp buffer-name) (not (string-empty-p buffer-name)))
                          buffer-name
                        "CSV Data Table"))))

;;;  Processing a region of tabular data

;;;  select default speaking action

(defvar emacsvox-table-select-automatic-speaking-method-prompt
  "Select: b both c column d default r row f filter row g filter column "
  "Prompt to display when selecting automatic speaking method for
table elements")

(defun emacsvox-table-select-automatic-speaking-method ()
  "Interactively select the kind of automatic speech to produce when
browsing table elements"
  (interactive)
  
  (message emacsvox-table-select-automatic-speaking-method-prompt)
  (let ((key (read-char)))
    (setq emacsvox-table-speak-element
          (cl-case  key
            (?b 'emacsvox-table-speak-both-headers-and-element)
            (?c 'emacsvox-table-speak-column-header-and-element)
            (?r 'emacsvox-table-speak-row-header-and-element)
            (?d 'emacsvox-table-speak-current-element)
            (?f 'emacsvox-table-speak-row-filtered)
            (?g 'emacsvox-table-speak-column-filtered)
            (?. 'emacsvox-table-speak-coordinates)
            (otherwise (message "Invalid method specified")
                       emacsvox-table-speak-element)))
    (emacsvox-icon 'button)))

;;;  Navigating the table:

(defun emacsvox-table-next-row (&optional count)
  "Move to the next row if possible"
  (interactive "p")
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (setq count (or count 1))
  (emacsvox-table-move-down emacsvox-table count)
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element))

(defun emacsvox-table-previous-row (&optional count)
  "Move to the previous row if possible"
  (interactive "p")
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (setq count (or count 1))
  (emacsvox-table-move-up emacsvox-table count)
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element))

(defun emacsvox-table-next-column (&optional count)
  "Move to the next column if possible"
  (interactive "p")
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (setq count (or count 1))
  (emacsvox-table-move-right emacsvox-table count)
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element))

(defun emacsvox-table-previous-column (&optional count)
  "Move to the previous column  if possible"
  (interactive "p")
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (setq count (or count 1))
  (emacsvox-table-move-left emacsvox-table count)
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element))

(defun emacsvox-table-goto (row column)
  "Prompt for a table cell coordinates and jump to it."
  (interactive "nRow:\nNColumn:")
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (emacsvox-table-goto-cell emacsvox-table row column)
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element)
  (emacsvox-icon 'large-movement))

(defun emacsvox-table-goto-top ()
  "Goes to the top of the current column."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (emacsvox-table-goto-cell
   emacsvox-table
   0 (emacsvox-table-current-column emacsvox-table))
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element)
  (emacsvox-icon 'large-movement))

(defun emacsvox-table-goto-bottom ()
  "Goes to the bottom of the current column."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (emacsvox-table-goto-cell
   emacsvox-table

   (1- (emacsvox-table-num-rows emacsvox-table))
   (emacsvox-table-current-column
    emacsvox-table))
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element)
  (emacsvox-icon 'large-movement))

(defun emacsvox-table-goto-left ()
  "Goes to the left of the current row."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (emacsvox-table-goto-cell
   emacsvox-table
   (emacsvox-table-current-row emacsvox-table) 0)
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element)
  (emacsvox-icon 'left))

(defun emacsvox-table-goto-right ()
  "Goes to the right of the current row."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (emacsvox-table-goto-cell
   emacsvox-table
   (emacsvox-table-current-row emacsvox-table)
   (1- (emacsvox-table-num-columns emacsvox-table)))
  (emacsvox-table-synchronize-display)
  (funcall emacsvox-table-speak-element)
  (emacsvox-icon 'right))

;;;  searching and finding:

(defun emacsvox-table-search (&optional what)
  "Search the table for matching elements.  Interactively prompts for
row or column to search and pattern to look for.    If there is a match, makes
the matching cell current. When called from a program, `what' can
  be either `row' or `column'."
  (interactive "P")
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (message "Search   in: r row c column")
  (let* ((row (emacsvox-table-current-row emacsvox-table))
         (column (emacsvox-table-current-column emacsvox-table))
         (found nil)
         (slice
          (or what
              (cl-case (read-char)
                (?r 'row)
                (?c 'column)
                (otherwise (error "Can only search in either row or column")))))
         (pattern
          (read-string
           (format "Search in current  %s for: " slice))))
    (cond
     ((eq slice 'row)
      (setq found
            (emacsvox-table-find-match-in-row
             emacsvox-table row pattern 'string-match)))
     ((eq slice 'column)
      (setq found
            (emacsvox-table-find-match-in-column
             emacsvox-table column pattern 'string-match)))
     (t (error "Invalid search")))
    (cond
     (found
      (cond
       ((eq slice 'row)
        (emacsvox-table-goto-cell emacsvox-table row found))
       ((eq slice 'column)
        (emacsvox-table-goto-cell emacsvox-table found column)))
      (emacsvox-table-synchronize-display)
      (emacsvox-icon 'search-hit))
     (t (emacsvox-icon 'search-miss)))
    (funcall emacsvox-table-speak-element)))

(defun emacsvox-table-search-row ()
  "Search in current table row."
  (interactive)
  (emacsvox-table-search 'row))

(defun emacsvox-table-search-column ()
  "Search in current table column."
  (interactive)
  (emacsvox-table-search 'column))

(defun emacsvox-table-search-headers ()
  "Search the table row or column headers.  Interactively prompts for
row or column to search and pattern to look for.  If there is a
match, makes the matching row or column current."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (message
   "Search headers : r row c column")
  (let* ((row (emacsvox-table-current-row emacsvox-table))
         (column (emacsvox-table-current-column emacsvox-table))
         (found nil)
         (slice
          (cl-case (read-char "Search headers : r row c column")
            (?r 'row)
            (?c 'column)
            (otherwise (error "Can only search in either row or column"))))
         (pattern
          (completing-read
           (format "Search %s headers for: " slice)
           (cond
            ((eq slice 'row)
             (append (emacsvox-table-row-header emacsvox-table) nil))
            ((eq slice 'column)
             (append (or (emacsvox-table-column-header emacsvox-table)
                         (user-error "This table has no column headers")) nil)))
           nil 'must-match)))
    (cond
     ((eq slice 'row)
      (setq found
            (emacsvox-table-find-match-in-column
             emacsvox-table 0 pattern 'string-match)))
     ((eq slice 'column)
      (setq found
            (emacsvox-table-find-match-in-row
             emacsvox-table 0 pattern 'string-match)))
     (t (error "Invalid search")))
    (cond
     (found
      (cond
       ((eq slice 'row)
        (emacsvox-table-goto-cell emacsvox-table  found column))
       ((eq slice 'column)
        (emacsvox-table-goto-cell emacsvox-table row found)))
      (emacsvox-table-synchronize-display)
      (emacsvox-icon 'search-hit))
     (t (emacsvox-icon 'search-miss)))
    (emacsvox-table-speak-both-headers-and-element)))

;;;  cutting and pasting tables:

(declare-function emacsvox--observe-copy "emacsvox-advice-editing")
(declare-function emacsvox--present-copy "emacsvox-advice-editing")

(defun emacsvox-table-ui--copy-text ()
  "Return all the text of the current element with its active speech marks."
  (require 'emacsvox-advice-editing)
  (if-let* ((spans (emacsvox-table-ui--current-spans))
            (row (emacsvox-table-current-row emacsvox-table))
            (column (emacsvox-table-current-column emacsvox-table))
            (span (nth column (aref spans row))))
      (emacsvox-table-reader--copy-span (car span) (cdr span))
    (format "%s" (emacsvox-table-current-element emacsvox-table))))

(defun emacsvox-table-copy-current-element-to-kill-ring ()
  "Copy current table element to kill ring."
  (interactive)
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (let* ((text (emacsvox-table-ui--copy-text))
         (copy (emacsvox--observe-copy #'kill-new (list text) t 'declined)))
    (when (called-interactively-p 'interactive)
      (if (eq (cdr copy) 'declined)
          (emacsvox--present-copy 'table-ui 'declined)
        (emacsvox-icon 'yank-object)
        (message "Copied element to kill ring")))))

(defun emacsvox-table-copy-current-element-to-register (register)
  "Copy current table element to specified register."
  (interactive (list (register-read-with-preview "Copy to register: ")))
  
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (let ((value (emacsvox-table-current-element emacsvox-table)))
    (set-register register
                  (if (stringp value) (emacsvox-table-ui--copy-text) value)))
  (when (called-interactively-p 'interactive)
    (emacsvox-icon 'select-object)
    (message "Copied element to register %c" register)))

;;;  variables

;; Implementing table editing and table clipboard.
(defvar emacsvox-table-clipboard nil
  "Variable to hold table copied to the clipboard.")

;;;   define table markup structure and accessors

(cl-defstruct (emacsvox-table-markup
               (:constructor
                emacsvox-table-make-markup))
  table-start
  table-end
  row-start
  row-end
  col-start
  col-end
  col-separator)

(defvar emacsvox-table-markup-table  (make-hash-table)
  "Hash table to hold mapping between major modes and mode specific
table markup.")

(defun emacsvox-table-markup-set-table (mode markup)
  
  (setf  (gethash mode emacsvox-table-markup-table) markup))

(defun emacsvox-table-markup-get-table (mode)
  
  (or (gethash mode emacsvox-table-markup-table)
      (gethash 'fundamental-mode emacsvox-table-markup-table)))

;;;   define table markup for the various modes of interest
(let ((html-table
       (emacsvox-table-make-markup
        :table-start "<TABLE>\n"
        :table-end "</TABLE>\n"
        :row-start "<TR>\n"
        :row-end "</TR>\n"
        :col-start "<TD>\n"
        :col-end "</TD>\n"
        :col-separator "")))
  (emacsvox-table-markup-set-table 'xml-mode html-table)
  (emacsvox-table-markup-set-table 'nxml-mode html-table)
  (emacsvox-table-markup-set-table 'html-helper-mode html-table))

(emacsvox-table-markup-set-table 'latex2e-mode
                                 (emacsvox-table-make-markup
                                  :table-start "\\begin{tabular}{}\n"
                                  :table-end "\\end{tabular}\n"
                                  :row-start ""
                                  :row-end "\\\\\n"
                                  :col-start ""
                                  :col-end ""
                                  :col-separator " & "))
(emacsvox-table-markup-set-table 'latex-mode
                                 (emacsvox-table-markup-get-table
                                  'latex2e-mode))

(emacsvox-table-markup-set-table 'LaTeX-mode
                                 (emacsvox-table-markup-get-table
                                  'latex2e-mode))

(emacsvox-table-markup-set-table 'TeX-mode
                                 (emacsvox-table-markup-get-table
                                  'latex2e-mode))

(emacsvox-table-markup-set-table
 'org-mode
 (emacsvox-table-make-markup
  :table-start ""
  :table-end ""
  :row-start "|"
  :row-end "|\n"
  :col-start ""
  :col-end ""
  :col-separator "|"))

(emacsvox-table-markup-set-table 'fundamental-mode
                                 (emacsvox-table-make-markup
                                  :table-start ""
                                  :table-end ""
                                  :row-start ""
                                  :row-end "\n"
                                  :col-start "\""
                                  :col-end "\""
                                  :col-separator ", "))

(emacsvox-table-markup-set-table
 'text-mode
 (emacsvox-table-make-markup
  :table-start
  "\n------------------------------------------------------------\n"
  :table-end
  "\n------------------------------------------------------------\n"
  :row-start ""
  :row-end "\n"
  :col-start ""
  :col-end ""
  :col-separator "\t"))

;;;  copy and paste tables

(defun emacsvox-table-ui--transfer-value (value text)
  "Carry only explicit voices and redaction from displayed TEXT onto VALUE.
Keep unrelated display properties, including existing folds, intact."
  (let (copy)
    (pcase-dolist (`(,start ,end ,props) (object-intervals text))
      (dolist (property '(personality emacsvox-aural--password-source))
        (when-let* ((mark (plist-get props property)))
          (unless copy
            (setq copy (if (stringp value) (copy-sequence value) text)))
          (put-text-property start end property mark copy)
          (emacsvox--overlay-nonsticky start end (list property) copy))))
    (or copy value)))

(defun emacsvox-table-ui--transfer-table ()
  "Keep current speech marks with their own cells on paste and sort.
The read-only browser can acquire new voices or marked overlays
after rendering.  Use one snapshot and preserve the original types
and properties of ordinary values."
  (save-restriction
    (widen)
    (let ((table emacsvox-table))
      (when-let* ((spans (emacsvox-table-ui--current-spans))
                  (text (emacsvox-table-ui--view-text (point-min) (point-max)))
                  ((or (text-properties-at 0 text) (next-property-change 0 text))))
        (cl-labels
            ((element (value span)
               (emacsvox-table-ui--transfer-value
                value (substring text (1- (car span)) (1- (cdr span)))))
             (row (values ranges)
               (cl-map 'vector #'element values ranges)))
          (setq table
                (emacsvox-table-make-table
                 (cl-map 'vector #'row (emacsvox-table-elements table) spans)))
          (unless (emacsvox-table-column-header emacsvox-table)
            (setf (emacsvox-table-column-header table) nil))
          (emacsvox-table-goto-cell
           table (emacsvox-table-current-row emacsvox-table)
           (emacsvox-table-current-column emacsvox-table))))
      table)))

(defun emacsvox-table-copy-to-clipboard ()
  "Copy table in current buffer to the table clipboard.
Current buffer must be in emacsvox-table mode."
  (interactive)
  
  (cl-assert (eq   major-mode 'emacsvox-table-mode)  nil "Not in table mode.")
  (cl-assert  (boundp 'emacsvox-table) nil "No table here")
  (setq emacsvox-table-clipboard (emacsvox-table-ui--transfer-table))
  (message "Copied current table to emacsvox table clipboard."))

(defun emacsvox-table-paste-from-clipboard ()
  "Paste the emacsvox table clipboard into the current buffer.
Use the major  mode of this buffer to  decide what kind of table
markup to use."
  (interactive)
  (unless emacsvox-table-clipboard
    (user-error "The Emacsvox table clipboard is empty"))
  (let ((mode  major-mode)
        (markup nil)
        (table (emacsvox-table-elements emacsvox-table-clipboard))
        (read-only buffer-read-only)
        (table-start nil)
        (table-end nil)
        (row-start nil)
        (row-end nil)
        (col-start nil)
        (col-end nil)
        (col-separator nil))
    (cond
     (read-only (error "Cannot paste into read only buffer."))
     (t
      (setq markup  (emacsvox-table-markup-get-table mode))
      (setq table-start (emacsvox-table-markup-table-start markup)
            table-end (emacsvox-table-markup-table-end markup)
            row-start (emacsvox-table-markup-row-start markup)
            row-end (emacsvox-table-markup-row-end markup)
            col-start (emacsvox-table-markup-col-start markup)
            col-end (emacsvox-table-markup-col-end markup)
            col-separator (emacsvox-table-markup-col-separator markup))
      (insert (format "%s" table-start))
      (cl-loop
       for row across table
       do
       (insert (format "%s" row-start))
       (let
           ((current 0)
            (final (length row)))
         (cl-loop
          for column across row do
          (insert (format "%s %s %s"
                          col-start column col-end))
          (cl-incf current)
          (unless (= current final)
            (insert
             (format "%s" col-separator)))))
       (insert (format "%s" row-end)))
      (insert (format "%s" table-end))))))

;;;   table sorting:

(defun emacsvox-table-ui--sort-key (value)
  "Return a number for numeric cells or the displayed string for other VALUEs."
  (cond ((numberp value) value)
        ((and (stringp value)
              (string-match-p
               (rx string-start (* blank) (? (any "+-"))
                   (or (seq (+ digit) (? "." (* digit))) (seq "." (+ digit)))
                   (? (any "eE") (? (any "+-")) (+ digit)) (* blank) string-end)
               value))
         (string-to-number (string-trim value)))
        (t (format "%s" (or value "")))))

(defun emacsvox-table-sort-on-current-column ()
  "Open a view sorted on this column, retaining its headers and all data rows."
  (interactive)
  (cl-assert (eq major-mode 'emacsvox-table-mode) nil "Not in table mode.")
  (let* ((column (emacsvox-table-current-column emacsvox-table))
         (row-filter emacsvox-table-speak-row-filter)
         (column-filter emacsvox-table-speak-column-filter)
         (titles emacsvox-table-reader-titles)
         (data-position emacsvox-table-reader-data-position)
         (rows (append (emacsvox-table-elements
                        (emacsvox-table-ui--transfer-table)) nil))
         (header (and (emacsvox-table-column-header emacsvox-table) (pop rows)))
         (sorted (sort rows :key (lambda (row) (emacsvox-table-ui--sort-key (aref row column)))
                       :lessp (lambda (a b)
                                (if (numberp a) (or (stringp b) (< a b))
                                  (and (stringp b) (string-lessp a b))))))
         (table (emacsvox-table-make-table (vconcat (if header (cons header sorted) sorted)))))
    (unless header (setf (emacsvox-table-column-header table) nil))
    (emacsvox-table-ui--display
     table (format "sorted-on-%d" column) (cons 'sorted (current-buffer)))
    (setq emacsvox-table-speak-row-filter row-filter
          emacsvox-table-speak-column-filter column-filter)
    (setq-local emacsvox-table-reader-titles titles
                emacsvox-table-reader-data-position data-position)
    (emacsvox-table-goto-cell emacsvox-table (if (and header sorted) 1 0) column)
    (emacsvox-table-synchronize-display)
    (emacsvox-table-ui--submit
     (emacsvox-table-reader--cell-speech (emacsvox-table-ui--snapshot))
     'navigation 'cell 'large-movement)))

;;;   persistent store

(defun emacsvox-table-ui-generate-key ()
  "Generates a key for current context.
The key is used when persisting out the filter setting for
future  use."
  
  (or (buffer-file-name)
      (format "%s:%s" (buffer-name) major-mode)))

(defvar emacsvox-table-ui-filter-table (make-hash-table :test 'equal)
  "Stores table filter  settings.")

(defun emacsvox-table-ui-filter-set (key filter)
  "Map filter to key."
  
  (setf (gethash key emacsvox-table-ui-filter-table) filter))

(defun emacsvox-table-ui-filter-get (key)
  "Lookup key and return corresponding filter. "
  
  (gethash key emacsvox-table-ui-filter-table))

(defun emacsvox-table-ui-filter-load (file)
  "Load filter settings from FILE.
Choose a file you trust.  This command loads it as Emacs Lisp."
  (interactive
   (list
    (read-file-name "Load filter settings  from file: "
                    emacsvox-user-directory
                    ".table-ui-filter")))
  (condition-case nil
      (progn
        (load
         (expand-file-name  file emacsvox-user-directory)))
    (error (message "Error loading resources from %s "
                    file))))

(defun emacsvox-table-ui--save-settings (variable file)
  "Save the entries of VARIABLE in FILE without replacing an open draft.
Each entry uses the existing form so loading a file adds to the table."
  (require 'emacsvox-speak)
  (let ((settings (symbol-value variable)))
    (emacsvox--save-generated-settings
     (expand-file-name file emacsvox-user-directory)
     (lambda ()
       (insert ";;; Auto-generated. -*- lexical-binding: t; -*-\n")
       (maphash
        (lambda (key value)
          (insert (format "\n(setf\n (gethash %S %s)\n (quote %S))"
                          key variable value)))
        settings)))))

(defun emacsvox-table-ui-filter-save (file)
  "Save out filter settings."
  (interactive
   (list
    (read-file-name "Save table-ui-filter settings  to file: "
                    emacsvox-user-directory
                    ".table-ui-filter")))
  (emacsvox-table-ui--save-settings 'emacsvox-table-ui-filter-table file))

(provide  'emacsvox-table-ui)

;;; emacsvox-table-ui.el ends here
