;;; emacsvox-terminal-review-display.el --- Render and navigate a frozen terminal  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Work only with copies of a redacted screen and its completion rows.
;; Opening a window, controlling the source terminal and choosing speech
;; belong to the review commands.

;;; Code:

(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-output)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal-review--snapshot nil
  "Immutable terminal screen copied for this review buffer.")

(defvar-local emacsvox-terminal-review--completion nil
  "Immutable completion/help presentation copied for this review buffer.")

(defvar-local emacsvox-terminal-review--focus nil
  "Immutable conservative focus inference copied for this review buffer.")

(defvar-local emacsvox-terminal-review--view 'screen
  "Kind of frozen content currently rendered in this review buffer.")

(defun emacsvox-terminal-review--copy-data (value)
  "Return a deep mutable-container and string copy of data-only VALUE."
  (cond
   ((stringp value) (copy-sequence value))
   ((consp value)
    ;; Style lists can contain one entry per cell.  Recurse only into
    ;; nested data and preserve dotted tails such as the screen size.
    (let (items)
      (while (consp value)
        (push (emacsvox-terminal-review--copy-data (car value)) items)
        (setq value (cdr value)))
      (nconc (nreverse items) (emacsvox-terminal-review--copy-data value))))
   ((vectorp value)
    (apply
     #'vector
     (mapcar #'emacsvox-terminal-review--copy-data (append value nil))))
   (t value)))

(defun emacsvox-terminal-review--normalized-face-property (normalized)
  "Return an Emacs face property reconstructed from NORMALIZED face data."
  (when normalized
    (let ((faces (copy-sequence (plist-get normalized :faces)))
          attributes)
      (dolist (entry (plist-get normalized :attributes))
        (setq attributes
              (append attributes (list (car entry) (cdr entry)))))
      (cond
       ((and faces attributes) (append faces (list attributes)))
       ((cdr faces) faces)
       ((car faces) (car faces))
       (attributes attributes)))))

(defun emacsvox-terminal-review--apply-styles ()
  "Apply normalized frozen screen styles to the current review buffer."
  (let* ((snapshot emacsvox-terminal-review--snapshot)
         (text-length (length (or (plist-get snapshot :text) "")))
         (origin (point-min)))
    (dolist (run (plist-get snapshot :styles))
      (let* ((start (+ origin (max 0 (car run))))
             (end (+ origin (min text-length (cadr run))))
             (style (caddr run))
             (face
              (emacsvox-terminal-review--normalized-face-property
               (plist-get style :face)))
             (mouse-face
              (emacsvox-terminal-review--normalized-face-property
               (plist-get style :mouse-face)))
             properties)
        (when face (setq properties (append properties (list 'face face))))
        (when mouse-face
          (setq properties
                (append properties (list 'mouse-face mouse-face))))
        (when-let* ((traits (copy-sequence (plist-get style :traits))))
          (setq properties (append properties (list 'emacsvox-terminal-style-traits traits
                                                    'emacsvox-eat-style-traits traits))))
        (when (and properties (< start end))
          (add-text-properties start end properties))))))

(defun emacsvox-terminal-review--rows (&optional view)
  "Return frozen rows for VIEW, defaulting to the current review view."
  (pcase (or view emacsvox-terminal-review--view)
    ('completion (plist-get emacsvox-terminal-review--completion :rows))
    (_ (plist-get emacsvox-terminal-review--snapshot :rows))))

(defun emacsvox-terminal-review--render (view)
  "Render immutable terminal VIEW in the current read-only review buffer."
  (let ((rows (emacsvox-terminal-review--rows view))
        (cursor-row
         (and (eq view 'screen)
              (plist-get emacsvox-terminal-review--snapshot :cursor-row)))
        (focus-start
         (and (eq view 'screen)
              (plist-get emacsvox-terminal-review--focus :row-start)))
        (focus-end
         (and (eq view 'screen)
              (plist-get emacsvox-terminal-review--focus :row-end)))
        (inhibit-read-only t)
        (inhibit-modification-hooks t))
    (setq emacsvox-terminal-review--view view)
    (erase-buffer)
    (cl-loop
     for row in rows
     for index from 0
     do
     (let ((start (point)))
       (insert (emacsvox-terminal--sanitize-output-row row) "\n")
       ;; Keep the old properties readable by existing review extensions.
       (add-text-properties
        start (point)
        (append
         (list 'emacsvox-terminal-review-row index
               'emacsvox-terminal-review-view view
               'emacsvox-eat-review-row index
               'emacsvox-eat-review-view view
               'rear-nonsticky t)
         (when (and (integerp cursor-row) (= index cursor-row))
           '(emacsvox-terminal-review-cursor t emacsvox-eat-review-cursor t))
         (when (and (integerp focus-start) (integerp focus-end)
                    (<= focus-start index focus-end))
           (list 'emacsvox-terminal-review-focus emacsvox-terminal-review--focus
                 'emacsvox-eat-review-focus emacsvox-terminal-review--focus))))))
    (when (eq view 'screen) (emacsvox-terminal-review--apply-styles))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun emacsvox-terminal-review--row-position ()
  "Keep the end of the buffer on the last retained row's newline."
  (if (and (eobp) (not (bobp))) (1- (point)) (point)))

(defun emacsvox-terminal-review--row-at-point ()
  "Return the zero-based frozen row represented at point, or nil."
  (get-text-property (emacsvox-terminal-review--row-position) 'emacsvox-terminal-review-row))

(defun emacsvox-terminal-review--goto-row (row)
  "Go to zero-based ROW and return the destination and any limit."
  (when-let* ((destination (emacsvox-terminal--review-destination
                            row (length (emacsvox-terminal-review--rows)))))
    (goto-char (point-min))
    (forward-line (car destination))
    destination))

(defun emacsvox-terminal-review--current-row ()
  "Return styled row data at point, including at the final newline."
  (save-excursion
    (goto-char (emacsvox-terminal-review--row-position))
    (when-let* ((row (emacsvox-terminal-review--row-at-point)))
      (let ((start (pos-bol)))
        (list :index row :count (length (emacsvox-terminal-review--rows))
              :view emacsvox-terminal-review--view
              :cursor (get-text-property start 'emacsvox-terminal-review-cursor)
              :focus (get-text-property start 'emacsvox-terminal-review-focus)
              :text (buffer-substring start (pos-eol)))))))

(defun emacsvox-terminal-review--styled-regions ()
  "Return nonblank selection-like regions from the frozen screen."
  (seq-filter
   (lambda (region)
     (emacsvox-terminal--bounded-focus-text (plist-get region :text)))
   (emacsvox-terminal--highlight-regions emacsvox-terminal-review--snapshot)))

(defun emacsvox-terminal-review--styled-region-at-offset (regions offset)
  "Return the member of REGIONS containing frozen screen OFFSET."
  (seq-find
   (lambda (region)
     (<= (plist-get region :start) offset
         (1- (plist-get region :end))))
   regions))

(defun emacsvox-terminal--freeze-focus (screen focus)
  "Translate the copied FOCUS in SCREEN into full terminal coordinates."
  (let ((copy (emacsvox-terminal-review--copy-data focus)))
    (when copy
      (dolist (layer (plist-get screen :layout))
        (dolist (key '(:row-start :row-end :column-start :column-end))
          (when (integerp (plist-get copy key))
            (cl-incf (plist-get copy key)
                     (nth (if (memq key '(:row-start :row-end)) 2 3) layer))))))
    copy))

(defun emacsvox-terminal-review--select-styled-region (direction)
  "Move in DIRECTION and return the selected region and its neighbours."
  (unless (eq emacsvox-terminal-review--view 'screen)
    (emacsvox-terminal-review--render 'screen))
  (let* ((regions (emacsvox-terminal-review--styled-regions))
         (offset (- (point) (point-min)))
         (current
          (emacsvox-terminal-review--styled-region-at-offset regions offset))
         (anchor (if current (plist-get current :start) offset))
         (region
          (if (eq direction 'next)
              (seq-find
               (lambda (candidate)
                 (if current
                     (> (plist-get candidate :start) anchor)
                   (>= (plist-get candidate :start) anchor)))
               regions)
            (seq-find
             (lambda (candidate)
               (< (plist-get candidate :start) anchor))
             (reverse regions)))))
    (when region
      (goto-char (+ (point-min) (plist-get region :start)))
      (cons region regions))))

(provide 'emacsvox-terminal-review-display)
;;; emacsvox-terminal-review-display.el ends here
