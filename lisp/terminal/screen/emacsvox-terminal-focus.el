;;; emacsvox-terminal-focus.el --- Terminal cursor and highlight detection  -*- lexical-binding: t; -*-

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

;; Identify a change of focus from highlights, cursor positions and the
;; direction of the last key.  Keep only a bounded label for review.

;;; Code:

(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-area)

(eval-when-compile (require 'cl-lib))

(defconst emacsvox-terminal--maximum-focus-characters 240
  "Maximum characters retained for one inferred terminal focus object.")

(defun emacsvox-terminal--row-for-offset (starts offset)
  "Return the row in STARTS containing character OFFSET."
  (let ((low 0)
        (high (1- (length starts))))
    (while (< low high)
      (let ((middle (/ (+ low high 1) 2)))
        (if (<= (aref starts middle) offset)
            (setq low middle)
          (setq high (1- middle)))))
    low))

(defun emacsvox-terminal--offset-coordinates (text starts offset)
  "Return zero-based row and display column for OFFSET in TEXT using STARTS."
  (let* ((bounded (max 0 (min offset (length text))))
         (row (emacsvox-terminal--row-for-offset starts bounded))
         (row-start (aref starts row)))
    (cons row (string-width (substring text row-start bounded)))))

(defun emacsvox-terminal--highlight-regions (snapshot)
  "Return compact selection-like rendered regions from SNAPSHOT."
  (let* ((text (or (plist-get snapshot :text) ""))
         (starts (emacsvox-terminal--row-start-offsets text))
         regions)
    (dolist (run (plist-get snapshot :styles))
      (let* ((start (max 0 (car run)))
             (end (min (length text) (cadr run)))
             (style (caddr run))
             (signature (emacsvox-terminal--highlight-signature style)))
        (when (and signature (< start end))
          (let* ((start-coordinates
                  (emacsvox-terminal--offset-coordinates text starts start))
                 (end-coordinates
                  (emacsvox-terminal--offset-coordinates
                   text starts (max start (1- end))))
                 (region
                  (list
                   :start start :end end
                   :row-start (car start-coordinates)
                   :row-end (car end-coordinates)
                   :column-start (cdr start-coordinates)
                   :column-end
                   (cdr
                    (emacsvox-terminal--offset-coordinates text starts end))
                   :signature signature
                   :traits (copy-sequence (plist-get style :traits)))))
            (if-let* ((previous (car regions))
                      ((= (plist-get previous :end) start))
                      ((= (plist-get previous :row-end)
                          (plist-get region :row-start)))
                      ((equal (plist-get previous :signature) signature)))
                (setcar
                 regions
                 (plist-put
                  (plist-put
                   (plist-put
                    previous :end end)
                   :column-end (plist-get region :column-end))
                  :traits
                  (delete-dups
                   (append (plist-get previous :traits)
                           (plist-get region :traits)))))
              (push region regions))))))
    (mapcar
     (lambda (region)
       (plist-put
        region :text
        (string-trim
         (substring
          text (plist-get region :start) (plist-get region :end)))))
     (nreverse regions))))

(defun emacsvox-terminal--unique-highlight (screen top end &optional accept)
  "Return the only plausible highlight between TOP and END in SCREEN.
END is exclusive.  ACCEPT can exclude a number margin or check the
reported column.  Leave the position unknown if several regions fit."
  (let ((hits (cl-remove-if-not
               (lambda (region)
                 (and (<= top (plist-get region :row-start))
                      (< (plist-get region :row-end) end)
                      (or (not accept) (funcall accept region))))
               (emacsvox-terminal--highlight-regions screen))))
    (and (length= hits 1) (car hits))))

(defun emacsvox-terminal--same-highlight-region-p (left right)
  "Return non-nil when LEFT and RIGHT identify the same styled region."
  (and (= (plist-get left :start) (plist-get right :start))
       (= (plist-get left :end) (plist-get right :end))
       (equal (plist-get left :signature)
              (plist-get right :signature))))

(defun emacsvox-terminal--coordinate-direction-p
    (direction old-row old-column new-row new-column)
  "Return non-nil when OLD to NEW coordinates agree with DIRECTION."
  (when (and (integerp old-row) (integerp old-column)
             (integerp new-row) (integerp new-column))
    (pcase direction
      ('up (< new-row old-row))
      ('down (> new-row old-row))
      ('left (and (= new-row old-row) (< new-column old-column)))
      ('right (and (= new-row old-row) (> new-column old-column)))
      ('forward
       (or (> new-row old-row)
           (and (= new-row old-row) (> new-column old-column))))
      ('backward
       (or (< new-row old-row)
           (and (= new-row old-row) (< new-column old-column)))))))

(defun emacsvox-terminal--bounded-focus-text (text)
  "Return bounded, control-free terminal focus TEXT, or nil when unusable."
  (let ((sanitized
         (string-trim (emacsvox-terminal--sanitize-output-row text))))
    (when (and (not (string-empty-p sanitized))
               (string-match-p "[[:alnum:]]" sanitized))
      (if (> (length sanitized) emacsvox-terminal--maximum-focus-characters)
          (concat
           (substring sanitized 0 emacsvox-terminal--maximum-focus-characters)
           "…")
        sanitized))))

(defun emacsvox-terminal--style-focus-change (old new diff navigation)
  "Return a conservative paired-style focus change from OLD to NEW.
DIFF and content-free NAVIGATION provide causal evidence."
  (when (and old new navigation
             (plist-get diff :style-changed)
             (not (plist-get diff :text-changed))
             (not (plist-get diff :size-changed))
             (not (plist-get diff :alternate-screen-changed))
             (equal (plist-get old :generation)
                    (plist-get new :generation)))
    (let ((old-regions (emacsvox-terminal--highlight-regions old))
          (new-regions (emacsvox-terminal--highlight-regions new))
          gained lost)
      ;; Each screen supplies non-overlapping regions in display order.
      ;; Walk them together and stop as soon as a move is ambiguous.
      (while (and (or old-regions new-regions) (not (cdr gained)) (not (cdr lost)))
        (cond
         ((and old-regions new-regions
               (emacsvox-terminal--same-highlight-region-p
                (car old-regions) (car new-regions)))
          (pop old-regions)
          (pop new-regions))
         ((or (null old-regions)
              (and new-regions
                   (< (plist-get (car new-regions) :start)
                      (plist-get (car old-regions) :start))))
          (push (pop new-regions) gained))
         (t (push (pop old-regions) lost))))
      (when (and (= (length gained) 1) (= (length lost) 1))
        (let* ((new-region (car gained))
               (old-region (car lost))
               (direction (plist-get navigation :direction))
               (signature (plist-get new-region :signature))
               (text (emacsvox-terminal--bounded-focus-text
                      (plist-get new-region :text)))
               (row-span
                (1+ (- (plist-get new-region :row-end)
                       (plist-get new-region :row-start))))
               (region-direction-p
                (emacsvox-terminal--coordinate-direction-p
                 direction
                 (plist-get old-region :row-start)
                 (plist-get old-region :column-start)
                 (plist-get new-region :row-start)
                 (plist-get new-region :column-start)))
               (cursor-row (plist-get new :cursor-row))
               (cursor-proximity
                (cond
                 ((and (integerp cursor-row)
                       (<= (plist-get new-region :row-start) cursor-row)
                       (<= cursor-row (plist-get new-region :row-end)))
                  'within)
                 ((and (integerp cursor-row)
                       (<=
                        (min
                         (abs (- cursor-row
                                 (plist-get new-region :row-start)))
                         (abs (- cursor-row
                                 (plist-get new-region :row-end))))
                        1))
                  'adjacent)))
               (cursor-direction-p
                (or
                 (not (plist-get diff :cursor-moved))
                 (emacsvox-terminal--coordinate-direction-p
                  direction
                  (plist-get old :cursor-row)
                  (plist-get old :cursor-column)
                  (plist-get new :cursor-row)
                  (plist-get new :cursor-column))))
               (score
                (+ 4
                   (if (plist-get signature :inverse-like) 2 1)
                   (if (eq cursor-proximity 'within) 2
                     (if (eq cursor-proximity 'adjacent) 1 0))
                   (if region-direction-p 2 0)
                   (if (and (plist-get diff :cursor-moved)
                            cursor-direction-p)
                       1 0)
                   (if (<= row-span 2) 1 0))))
          (when (and text
                     (<= row-span 2)
                     region-direction-p
                     cursor-direction-p
                     (>= score 8))
            (list
             :kind 'highlight
             :text text
             :row-start (plist-get new-region :row-start)
             :row-end (plist-get new-region :row-end)
             :column-start (plist-get new-region :column-start)
             :column-end (plist-get new-region :column-end)
             :traits (plist-get new-region :traits)
             :direction direction
             :score score
             :confidence (if (>= score 10) 'high 'medium)
             :generation (plist-get new :generation)
             :identity
             (list
              'highlight (plist-get new :generation)
              (plist-get new-region :row-start)
              (plist-get new-region :column-start)
              signature text))))))))

(defun emacsvox-terminal--alternate-horizontal-p (navigation diff snapshot)
  "Whether NAVIGATION is a verified horizontal edit movement on SNAPSHOT.
Ignore Tab, a selection change or a text redraw in DIFF."
  (and (plist-get diff :alternate-editing)
       (or (memq (plist-get navigation :direction) '(left right))
           (eq (plist-get navigation :unit) 'word))
       (equal (plist-get navigation :cursor-row) (plist-get snapshot :cursor-row))
       (or (not (plist-get diff :text-changed)) (plist-get diff :status-refresh))
       (not (plist-get diff :style-changed))))

(defun emacsvox-terminal--alternate-history-start (old new navigation)
  "Locate recalled input when NAVIGATION replaces one shell field in OLD.
The prompt and the rest of the active region must survive in NEW.  A
clock update or output in a neighbouring pane can accompany the recall."
  (when-let* (((memq (plist-get navigation :direction) '(up down)))
              ((memq (plist-get navigation :unit) '(arrow history)))
              ((and (plist-get old :alternate-screen) (plist-get new :alternate-screen)))
              ((not (or (plist-get old :activity) (plist-get new :activity))))
              ((equal (plist-get old :size) (plist-get new :size)))
              (row (plist-get new :cursor-row))
              ((equal row (plist-get old :cursor-row)))
              ((equal row (plist-get navigation :cursor-row)))
              (start (emacsvox-terminal--shell-input-start old))
              ((equal start (emacsvox-terminal--shell-input-start new)))
              (area (emacsvox-terminal--application-area new))
              ((emacsvox-terminal--same-area-p (emacsvox-terminal--application-area old) area))
              (top (plist-get area :top))
              (bottom (plist-get area :bottom))
              ((<= top row (1- bottom)))
              (before (plist-get old :rows))
              (after (plist-get new :rows))
              ((= (length before) (length after)))
              ((not (equal (nth row before) (nth row after))))
              ((equal (substring (nth row before) 0 start) (substring (nth row after) 0 start))))
    (when (cl-loop for y from top below bottom
                   for a on (nthcdr top before) for b on (nthcdr top after)
                   always (or (= row y) (equal (car a) (car b))))
      start)))

(defun emacsvox-terminal--cursor-row-focus-change (old new diff navigation)
  "Return a conservative alternate-screen cursor-row change from OLD to NEW."
  (let ((direction (plist-get navigation :direction)))
    (when (and old new navigation
               (plist-get new :alternate-screen)
               (plist-get diff :cursor-moved)
               (not (plist-get diff :text-changed))
               (not (plist-get diff :style-changed))
               (not (plist-get diff :size-changed))
               (not (plist-get diff :alternate-screen-changed))
               (memq direction '(up down forward backward))
               (not (emacsvox-terminal--alternate-horizontal-p navigation diff new))
               (emacsvox-terminal--coordinate-direction-p
                direction
                (plist-get old :cursor-row)
                (plist-get old :cursor-column)
                (plist-get new :cursor-row)
                (plist-get new :cursor-column)))
      (when-let* ((row (plist-get new :cursor-row))
                  ((< -1 row (length (plist-get new :rows))))
                  (text
                   (emacsvox-terminal--bounded-focus-text
                    (nth row (plist-get new :rows)))))
        (list
         :kind 'cursor-row
         :text text
         :row-start row :row-end row
         :column-start 0 :column-end (string-width text)
         :direction direction
         :score 8 :confidence 'medium
         :generation (plist-get new :generation)
         :identity
         (list 'cursor-row (plist-get new :generation) row text))))))

(defun emacsvox-terminal--likely-focus-change (old new diff navigation)
  "Return the strongest conservative focus inference from OLD to NEW."
  (or (emacsvox-terminal--style-focus-change old new diff navigation)
      (emacsvox-terminal--cursor-row-focus-change old new diff navigation)))

(defun emacsvox-terminal--navigation-coordinate (position key)
  "Return the logical column or offset KEY at terminal POSITION.
EAT displays a cursor past the right margin on the last character."
  (when-let* ((value (plist-get position key)))
    (if (plist-get position :cursor-past-margin) (1+ value) value)))

(defun emacsvox-terminal--automatic-focus-p (focus)
  "Return non-nil when FOCUS has enough evidence for automatic speech."
  (or (eq (plist-get focus :kind) 'cursor-row)
      (and (eq (plist-get focus :kind) 'highlight)
           (eq (plist-get focus :confidence) 'high))))

(provide 'emacsvox-terminal-focus)
;;; emacsvox-terminal-focus.el ends here
