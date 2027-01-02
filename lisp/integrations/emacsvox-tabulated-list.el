;;; emacsvox-tabulated-list.el --- Speech-enable   -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop tabulated-list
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
;;; TABULATED-LIST ==  tabulated list mode
;; Speech-enable tabulated lists and provide commands for intelligent
;; spoken output 

;;; Code:

;;; Forward variable declarations:

(defvar tabulated-list-format)

;;   Required modules:

(require 'cl-lib)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-submission)
(require 'tabulated-list)
(require 'emacsvox-table-reader)

;;;  Map Faces:

(voice-setup-add-map 
 '(
   (tabulated-list-fake-header voice-bolden)))

;;;  Interactive Commands:

(defun emacsvox-tabulated-list--cell-facts (empty)
  "Return semantic facts for the current field, including EMPTY state."
  (append
   '(:role field)
   (when empty '(:states (empty)))))

(defun emacsvox-tabulated-list--module ()
  "Return the owning integration module for the current table."
  (or (bound-and-true-p emacsvox-aural-module) 'tabulated-list))

(defun emacsvox-tabulated-list--submit-cell (content facts &rest icons)
  "Submit cell CONTENT, FACTS, and compatibility ICONS through aural policy."
  (let ((arguments
         (list
          :facts facts
          :module (emacsvox-tabulated-list--module)
          :occasion 'navigation
          :compatibility-actions
          (mapcar #'emacsvox-aural-compatibility-icon icons))))
  (if (zerop (length content))
        (apply #'emacsvox-aural-submit-actions arguments)
      (apply #'emacsvox-aural-submit content arguments))))

(defun emacsvox-tabulated-list--column-starts ()
  "Return the positions of the printed columns on this row in display order."
  (save-excursion
    (let* ((inhibit-field-text-motion t)
           (end (line-end-position))
           (count (length tabulated-list-format))
           (starts (make-vector count nil)))
      (beginning-of-line)
      (dotimes (index count)
        (let* ((spec (elt tabulated-list-format index))
               (name (car spec))
               (start (text-property-any (point) end 'tabulated-list-column-name name)))
          (cond
           (start
            (aset starts index start)
            (goto-char start)
            (if (and (< (1+ index) count)
                     (eq name (car (elt tabulated-list-format (1+ index)))))
                ;; Adjacent cells sharing the same string object have no
                ;; property boundary.  Include the printer's right padding.
                (move-to-column (+ (current-column) (cadr spec)
                                   (or (plist-get (nthcdr 3 spec) :pad-right) 1)))
              (goto-char (next-single-property-change
                          start 'tabulated-list-column-name nil end))))
           ((and (= index (1- count))
                 (equal "" (emacsvox-tabulated-list--label
                            (elt (tabulated-list-get-entry) index))))
            (aset starts index end)))))
      starts)))

(defun emacsvox-tabulated-list--column-at-point ()
  "Return the printed column, treating padding as part of the nearest cell."
  (let* ((name (get-text-property (point) 'tabulated-list-column-name))
         (first (cl-position name tabulated-list-format :test #'equal :key #'car)))
    (cond
     ;; After a mark advances past the last row, point is in column zero.
     ;; An empty final field on a populated row still belongs to that row.
     ((null first) (if (and (eolp) (not (bolp))) (1- (length tabulated-list-format)) 0))
     ((not (cl-position name tabulated-list-format :start (1+ first)
                        :test #'equal :key #'car))
      first)
     (t
      (let ((starts (emacsvox-tabulated-list--column-starts)))
        (unless (cl-every #'integerp starts)
          (user-error "Cannot distinguish columns with the same heading"))
        (emacsvox-table-reader--index-at starts (point)))))))

(defun emacsvox-tabulated-list--span (value column starts)
  "Find the exact printed VALUE of COLUMN between cell STARTS.
The standard printer keeps the full value under a display ellipsis.
Exclude alignment spaces and never borrow a match in another cell."
  (when (and (stringp value) (not (string-empty-p value)))
    (let ((start (aref starts column))
          (end (if (< (1+ column) (length starts))
                   (aref starts (1+ column))
                 (line-end-position)))
          (case-fold-search nil))
      (when (and start end (<= start end))
        (save-match-data
          (save-excursion
            (goto-char start)
            (when (search-forward value end t)
              (cons (- (point) (length value)) (point)))))))))

(defun emacsvox-tabulated-list--cell-text (text)
  "Remove printer metadata from a fresh copy of the logical TEXT.
The tooltip and entry can contain unmarked copies of private fields."
  (remove-list-of-text-properties
   0 (length text) '(display help-echo tabulated-list-entry tabulated-list-id) text)
  text)

(defun emacsvox-tabulated-list-speak-cell (&optional movement-icon)
  "Speak the current cell with optional MOVEMENT-ICON."
  (interactive)
  (let* ((entry (or (tabulated-list-get-entry) (user-error "No entry here")))
         (column (emacsvox-tabulated-list--column-at-point))
         (name (car (elt tabulated-list-format column)))
         (label (emacsvox-tabulated-list--label (elt entry column)))
         (span (emacsvox-tabulated-list--span
                label column (emacsvox-tabulated-list--column-starts)))
         (value (if span
                    (emacsvox-tabulated-list--cell-text
                     (emacsvox-aural-source-substring (car span) (cdr span)))
                  label)))
    (when value
      (apply #'emacsvox-tabulated-list--submit-cell
             (if (called-interactively-p 'interactive) (concat name " " value) value)
             (emacsvox-tabulated-list--cell-facts (string-blank-p value))
             (append (when movement-icon (list movement-icon))
                     (when (zerop column) '(left))
                     (when (= column (1- (length tabulated-list-format))) '(right)))))))

(cl-loop
 for target in
 '(tabulated-list-next-column tabulated-list-previous-column)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after an interactive Tabulated List column movement."
       (when (ems-interactive-p ',target)
         (emacsvox-tabulated-list-speak-cell 'select-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox-tabulated-list--move-row (direction)
  "Move to the same column of the next visible entry in DIRECTION."
  (let* ((inhibit-field-text-motion t)
         (column (emacsvox-tabulated-list--column-at-point))
         (destination
          (save-excursion
            (beginning-of-line)
            (catch 'cell
              (while (zerop (forward-line direction))
                (when (and (tabulated-list-get-entry) (not (invisible-p (point))))
                  (throw 'cell (aref (emacsvox-tabulated-list--column-starts)
                                     column))))))))
    (unless destination
      (user-error "%s" (if (> direction 0) "No next entry" "No previous entry")))
    (goto-char destination)
    (emacsvox-tabulated-list-speak-cell 'select-object)))

(defun emacsvox-tabulated-list-next-row ()
  "Move to the next entry and speak the same column."
  (interactive)
  (emacsvox-tabulated-list--move-row 1))

(defun emacsvox-tabulated-list-previous-row ()
  "Move to the previous entry and speak the same column."
  (interactive)
  (emacsvox-tabulated-list--move-row -1))

(defun emacsvox-tabulated-list-setup ()
  "Setup Emacsvox"
  
  (cl-loop
   for b in
   '(
     ( "." emacsvox-tabulated-list-speak-cell)
     ("<down>"  emacsvox-tabulated-list-next-row)
     ("<left>" tabulated-list-previous-column)
     ("<right>" tabulated-list-next-column)
     ("<up>" emacsvox-tabulated-list-previous-row))
   do
   
   (emacsvox-keymap-update tabulated-list-mode-map b)))

(emacsvox-tabulated-list-setup)

;;; Explicit shared reading:

(defun emacsvox-tabulated-list--label (descriptor)
  "Return the logical text of a column DESCRIPTOR, or nil if unsupported."
  (cond ((stringp descriptor) descriptor)
        ((and (consp descriptor) (stringp (car descriptor))) (car descriptor))))

(defvar-local emacsvox-tabulated-list--cache nil
  "Printed rows indexed for the current buffer revision and visibility.")

(defun emacsvox-tabulated-list--printed-table (titles)
  "Index visible printed entries using TITLES, without calling a producer."
  (let (rows positions starts ends spans)
    (catch 'unsupported
      (save-excursion
        (goto-char (point-min))
        (while (< (point) (point-max))
          (let* ((start (point))
                 (end (min (next-single-property-change start 'tabulated-list-entry nil (point-max))
                           (next-single-property-change start 'tabulated-list-id nil (point-max))))
                 (entry (tabulated-list-get-entry)))
            (when (and entry (not (invisible-p start)))
              (let ((values (mapcar #'emacsvox-tabulated-list--label entry))
                    (cells (emacsvox-tabulated-list--column-starts)))
                (unless (and (= (length values) (length titles))
                             (cl-every #'stringp values)
                             (cl-every (lambda (pos) (and pos (not (invisible-p pos)))) cells))
                  (throw 'unsupported nil))
                (push start starts)
                (push end ends)
                (push values rows)
                (push (cl-loop for value in values for index from 0
                               collect (emacsvox-tabulated-list--span value index cells))
                      spans)
                (push cells positions)))
            (goto-char end))))
      (append (list :column-titles titles
                    :source-spans (vconcat (nreverse spans))
                    :source-clean #'emacsvox-tabulated-list--cell-text
                    :starts (vconcat (nreverse starts)) :ends (vconcat (nreverse ends)))
              (emacsvox-table-reader--index-rows
               (cons (point-min) (point-max)) (nreverse rows) (vconcat (nreverse positions)))))))

(defun emacsvox-tabulated-list--snapshot ()
  "Return the visible printed cell at point with its complete logical value."
  ;; Agent Shell uses the standard printer and adds a mark in the padding.
  (when (and (memq tabulated-list-printer
                   '(tabulated-list-print-entry agent-shell-buffer-list--print-entry))
             (> (length tabulated-list-format) 0)
             (tabulated-list-get-entry) (not (invisible-p (point))))
    (let* ((titles (mapcar #'car tabulated-list-format))
           ;; Moving or hiding an overlay can change the visible rows without
           ;; changing the buffer tick.  Ignore overlays that only paint text.
           (key (list (buffer-modified-tick) (point-min) (point-max) titles
                      (copy-tree buffer-invisibility-spec)
                      (cl-loop for ov in (overlays-in (point-min) (point-max))
                               when (overlay-get ov 'invisible)
                               collect (list (overlay-start ov) (overlay-end ov)
                                             (overlay-get ov 'invisible)))))
           (table (if (equal key (car emacsvox-tabulated-list--cache))
                      (cdr emacsvox-tabulated-list--cache)
                    (cdr (setq emacsvox-tabulated-list--cache
                               (cons key (emacsvox-tabulated-list--printed-table titles)))))))
      (when table
        (let ((row (emacsvox-table-reader--index-at (plist-get table :starts) (point)))
              (column (emacsvox-tabulated-list--column-at-point)))
          (when (and (>= row 0) (< (point) (aref (plist-get table :ends) row)))
            (emacsvox-table-reader--cell-at table row column)))))))

(defun emacsvox-tabulated-list--reader-submit (text occasion presentation icon)
  "Submit shared-reader TEXT with OCCASION, PRESENTATION and ICON."
  (let ((empty (and (eq presentation 'cell)
                    (string-blank-p
                     (or (plist-get emacsvox-table-reader--presentation-cell :data) "")))))
    (emacsvox-aural-submit
     text :module (emacsvox-tabulated-list--module) :occasion occasion
     :facts (emacsvox-tabulated-list--cell-facts empty)
     :compatibility-actions (list (emacsvox-aural-compatibility-icon icon)))))

(defun emacsvox-tabulated-list--reader-key (key command)
  "Offer reader COMMAND on KEY only when the application has no action there."
  (let* ((emacsvox-table-reader-mode nil)
         (binding (key-binding key)))
    (when (memq binding '(nil undefined self-insert-command)) command)))

(defvar emacsvox-tabulated-list--reader-map
  (let ((map (copy-keymap emacsvox-table-reader-mode-map)))
    ;; Keep the shared navigation and q-to-leave contract.  Application actions
    ;; win on all other keys, including text-button maps at point.  Commands
    ;; displaced by an application remain available by their M-x names.
    (dolist (key '("TAB" "<backtab>" "RET" "SPC" "r" "c" "." "="
                   "w" "a" "t" "T" "k"))
      (let* ((sequence (kbd key))
             (command (lookup-key map sequence)))
        (define-key map sequence
                    `(menu-item "Table reading" ,command
                                :filter ,(apply-partially
                                          #'emacsvox-tabulated-list--reader-key
                                          sequence)))))
    map)
  "Explicit reading map that preserves tabulated applications' action keys.")

(emacsvox-table-reader--register
 'tabulated-list-mode #'emacsvox-tabulated-list--snapshot
 #'emacsvox-tabulated-list--reader-submit emacsvox-tabulated-list--reader-map)

(provide 'emacsvox-tabulated-list)
;;;  end of file

                                        ; 
                                        ; 
                                        ;

;;; emacsvox-tabulated-list.el ends here
