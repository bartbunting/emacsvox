;;; emacsvox-terminal-mixer.el --- Read the selected mixer control  -*- lexical-binding: t; -*-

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

;; Follow the selected control in a rendered mixer. Meter activity,
;; neighbouring channels and the terminal cursor do not identify focus.
;; Never query or change a sound device from the speech integration.

;;; Code:

(require 'emacsvox-terminal-snapshot)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--mixer-operation (_activity event _action direction)
  "Classify EVENT and DIRECTION without deciding whether it succeeded."
  (cond
   ((memq event '(escape 27 3 f10)) 'cancel)
   ((memq event '(f3 f4 f5 f6 tab 9 return 13)) 'view)
   ((or (memq direction '(left right)) (memq event '(?h ?l ?n ?p))) 'move)
   ((memq event '(?m ?M ?< ?> ?, ?. ?\s)) 'switch)
   ((or (memq direction '(up down))
        (memq event '(home end prior next ?+ ?- ?= ?b ?B ?j ?k))
        (and (characterp event) (string-match-p "[0-9qweQWEzxcZXC]" (string event))))
    'adjust)))

(defun emacsvox-terminal--mixer-header (rows label)
  "Return the named LABEL from the left part of the mixer header ROWS."
  (let ((pattern (rx string-start (* (any "│| ")) (literal label) ":" (+ blank)
                     (group (+? nonl)) (or (>= 2 blank) " [" (any "│|") string-end))))
    (seq-some (lambda (line)
                (when (string-match pattern line)
                  (string-trim (match-string 1 line))))
              rows)))

(defun emacsvox-terminal--mixer-columns (line center radius)
  "Read up to RADIUS cells on either side of CENTER in LINE."
  (when-let* ((line) ((>= center radius))
              (start (emacsvox-terminal--column-index line (- center radius)))
              (end (emacsvox-terminal--column-index line (+ center radius))))
    (string-trim (substring line start end))))

(defun emacsvox-terminal--mixer-level (text)
  "Describe the mono or stereo percentages in TEXT."
  (when-let* ((text)
              ((string-match (rx string-start (group (repeat 1 3 digit))
                                 (optional "<>" (group (repeat 1 3 digit))) string-end)
                             text))
              (left (string-to-number (match-string 1 text)))
              (right (if (match-string 2 text) (string-to-number (match-string 2 text)) left))
              ((<= left 100)) ((<= right 100)))
    (if (= left right) (format "%d percent" left)
      (format "left %d percent, right %d percent" left right))))

(defun emacsvox-terminal--mixer-switch (rows label center)
  "Read only the switches under the slider at CENTER above LABEL in ROWS."
  (let (state)
    (cl-loop for row from (- label 4) to (- label 2)
             for line = (nth row rows)
             for mark = (emacsvox-terminal--mixer-columns line center 2)
             for flags = (emacsvox-terminal--mixer-columns line center 5)
             do
             (pcase mark
               ((or "│MM│" "|MM|") (push "muted" state))
               ((or "│OO│" "|OO|") (push "unmuted" state))
               ((or "│OM│" "|OM|") (push "left unmuted, right muted" state))
               ((or "│MO│" "|MO|") (push "left muted, right unmuted" state)))
             (pcase flags
               ("CAPTURE" (push "capture enabled" state))
               ("-------" (push "capture disabled" state))))
    (when state (string-join (nreverse state) ", "))))

(defun emacsvox-terminal--mixer-label (rows top bottom item)
  "Return the unique row and column of ITEM between TOP and BOTTOM of ROWS.
The slider names can sit several rows above the frame on a tall screen."
  (let (found)
    (catch 'ambiguous
      (cl-loop for line in (nthcdr top rows) for y from top below bottom
               do (let ((pos 0))
                    (while (string-match (rx "<" (group (+ (not (any "<>")))) ">") line pos)
                      (let* ((left (match-beginning 0))
                             (right (match-end 0))
                             (name (string-trim (match-string 1 line))))
                        (setq pos right)
                        (when (and (not (string-empty-p name)) (string-prefix-p name item))
                          (when found (throw 'ambiguous nil))
                          (setq found
                                (cons y (/ (+ (string-width (substring line 0 left))
                                              (string-width (substring line 0 right))) 2))))))))
      found)))

(defun emacsvox-terminal--mixer-display (screen area &optional _evidence)
  "Return the selected alsamixer control in AREA of SCREEN.
The item header and the bracketed footer must point to the same
control. Keep an incomplete redraw reserved for a later update."
  (when-let* (((plist-get screen :alternate-screen))
              ((eq (plist-get screen :cursor-type) :invisible))
              (rows (plist-get screen :rows))
              (top (plist-get area :top))
              (title (nth top rows))
              ((string-match-p (rx string-start (any "┌+") (* (any "─ -"))
                                   "AlsaMixer v" digit) title))
              (bottom (plist-get area :bottom))
              ((>= (- bottom top) 8)))
    (or
     (when-let* ((header (seq-take (nthcdr (1+ top) rows) 4))
                 (card (emacsvox-terminal--mixer-header header "Card"))
                 (item (emacsvox-terminal--mixer-header header "Item"))
                 (view-row (seq-find (lambda (s) (string-match-p "View:" s)) header))
                 ((string-match (rx "[" (group (or "Playback" "Capture" "All")) "]") view-row))
                 (view (match-string 1 view-row))
                 (position (emacsvox-terminal--mixer-label rows (+ top 6) bottom item))
                 (label (car position)) (center (cdr position))
                 (reading (emacsvox-terminal--mixer-columns (nth (1- label) rows) center 4)))
       (let ((level (emacsvox-terminal--mixer-level reading))
             (switch (emacsvox-terminal--mixer-switch rows label center)))
         (when (or level (and (string-empty-p reading) switch))
           (list :kind 'mixer :device card :view view :control item :column center
                 :level level :switch switch))))
     '(:kind mixer :incomplete t))))

(defun emacsvox-terminal--mixer-control-text (control)
  "Describe CONTROL including only confirmed channel and switch information."
  (string-join (delq nil (mapcar (lambda (key) (plist-get control key))
                                 '(:control :level :switch))) ", "))

(defun emacsvox-terminal--mixer-result (before after operation)
  "Return a confirmed mixer result for OPERATION between BEFORE and AFTER."
  (let* ((device (plist-get after :device))
         (view (plist-get after :view))
         (new-device (not (equal device (plist-get before :device))))
         (new-view (not (equal view (plist-get before :view))))
         (moved (or new-device new-view
                    (not (equal (plist-get before :control) (plist-get after :control)))
                    (not (equal (plist-get before :column) (plist-get after :column))))))
    (cond
     ((or (eq operation 'open) (and moved (memq operation '(move view))))
      (concat (cond ((or new-device (eq operation 'open)) (concat device ", " view ". "))
                    (new-view (concat view ". ")))
              (emacsvox-terminal--mixer-control-text after)))
     ((and (not moved) (memq operation '(adjust switch)))
      (when-let* ((key (if (eq operation 'adjust) :level :switch))
                  (value (plist-get after key))
                  ((not (equal value (plist-get before key)))))
        (concat (upcase (substring value 0 1)) (substring value 1)))))))

(defun emacsvox-terminal--mixer-describe (activity _screen)
  "Return the selected control in ACTIVITY without the moving meter."
  (list :rows (list (emacsvox-terminal--mixer-control-text activity))))

(provide 'emacsvox-terminal-mixer)
;;; emacsvox-terminal-mixer.el ends here
