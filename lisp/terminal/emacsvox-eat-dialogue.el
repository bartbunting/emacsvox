;;; emacsvox-eat-dialogue.el --- Read focused controls in EAT dialogues  -*- lexical-binding: t; -*-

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

;; A whiptail menu moves an invisible cursor with the selection.
;; Dialog keeps the cursor on a button and highlights a separate row.
;; Require a closed frame around the cursor and use redacted screen
;; cells. Omit field values on entry and during active-area review.
;; Visible fields still support typing, movement and deletion feedback.

;;; Code:

(require 'emacsvox-eat-prompt)
(require 'emacsvox-eat-output)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-eat--dialogue-frame (screen area)
  "Locate a button row and enclosing frame in AREA of SCREEN.
Dialog can draw the left and upper borders in concealed cells. Use
the complete bottom rule and right edge to recover their positions."
  (when-let* ((rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              (column (plist-get screen :cursor-column))
              (bottom (min (length rows) (plist-get area :bottom)))
              ((<= (plist-get area :top) row (- bottom 2)))
              (end (cl-loop for y from (1+ row) below bottom
                            for line in (nthcdr (1+ row) rows)
                            when (string-match (rx string-start (* blank) (? "└")
                                                   (group (>= 7 "─")) "┘" (* blank) string-end)
                                               line)
                            return y))
              (left (match-beginning 1))
              (right (match-end 1))
              ((<= 1 left column (1- right)))
              (buttons (seq-find
                        (lambda (y)
                          (and (>= y row)
                               (string-match-p
                                (rx string-start (* blank) (? "│") (* blank)
                                    (+ "<" (+ (not (any "<>"))) ">" (* blank)) "│" (* blank) string-end)
                                (nth y rows))))
                        (list (1- end) (- end 2))))
              (top (cl-loop for y downfrom (1- row) to (plist-get area :top)
                            for line = (string-trim-right (nth y rows))
                            while (= (string-width line) (1+ right))
                            when (string-suffix-p "┐" line) return y))
              (lines (emacsvox-eat--list-slice rows (1+ top) (1+ buttons)))
              ((cl-every (lambda (line)
                           (and (string-match-p (rx (any "│┤") (* blank) string-end) line)
                                (= (string-width (string-trim-right line)) (1+ right))
                                (>= (length line) (1+ left))
                                (memq (aref line (1- left)) '(?\s ?│))
                                (string-blank-p (substring line 0 (1- left)))))
                         lines)))
    (list :left left :first (1+ top) :buttons buttons :box (cons top end)
          :title (string-trim (nth top rows) "[ ┌─┤]+" "[ ┐─├]+")
          :lines (mapcar (lambda (line) (substring (string-trim-right line) left -1)) lines))))

(defun emacsvox-eat--dialogue-button (line column)
  "Return the button at COLUMN in LINE, relative to the frame."
  (let ((index (emacsvox-eat--column-index line column))
        (pos 0) result)
    (while (and index (not result) (string-match (rx "<" (group (+ (not (any "<>")))) ">") line pos))
      (setq pos (match-end 0))
      (when (<= (match-beginning 0) index (1- pos))
        (let ((name (string-trim (match-string 1 line))))
          (unless (string-empty-p name)
            (setq result (concat (if (string-equal-ignore-case name "ok") "OK" name) " button"))))))
    result))

(defun emacsvox-eat--dialogue-heading (frame stop)
  "Read the title and first paragraph of FRAME before row STOP."
  (let ((title (plist-get frame :title)) question)
    (cl-loop for line in (plist-get frame :lines) for y from (plist-get frame :first)
             for trimmed = (string-trim line)
             until (or (>= y stop) (string-match-p (rx string-start (any "┌└│")) trimmed)
                       (string-match-p (rx (>= 2 "_") string-end) trimmed)
                       (and question (string-empty-p trimmed)))
             unless (string-empty-p trimmed) do (push trimmed question))
    (emacsvox-eat--bounded-output
     (append (unless (string-empty-p title) (list title))
             (when question (list (string-join (nreverse question) " ")))))))

(defun emacsvox-eat--dialogue-item (line)
  "Read LINE without the scrollbar, naming checkbox or radio state."
  (let* ((label (string-trim line nil (rx (+ blank) (? (any "▮↑↓")) (* blank))))
         (label (string-clean-whitespace label)))
    (if (string-match (rx string-start (group (or "[ ]" "[*]" "[X]" "( )" "(*)" "(X)"))
                          blank (group (+ anything)) string-end) label)
        (concat (match-string 2 label) ", "
                (pcase (match-string 1 label)
                  ("[ ]" "unchecked") ("( )" "not selected")
                  ((pred (string-prefix-p "[")) "checked") (_ "selected")))
      label)))

(defun emacsvox-eat--dialogue-selection (screen frame start end)
  "Find a unique highlighted label between START and END in FRAME.
Compare the background or inverse video with the gap beside each
label. This ignores the differently coloured hotkeys on every row."
  (let ((styles (emacsvox-eat--style-cells screen))
        (starts (emacsvox-eat--row-start-offsets (plist-get screen :text)))
        (inset (plist-get frame :left)) found)
    (catch 'ambiguous
      (cl-loop for line in (plist-get frame :lines) for row from (plist-get frame :first)
               when (< start row end)
               do (when-let* (((string-match (rx string-start (* blank) "│" (* blank)
                                                 (group (not (any " │")))) line))
                              (index (match-beginning 1))
                              (offset (+ (aref starts row) inset index))
                              (style (emacsvox-eat--highlight-signature (aref styles offset)))
                              ((not (equal style (emacsvox-eat--highlight-signature
                                                  (aref styles (1- offset)))))))
                    (when found (throw 'ambiguous '(:incomplete t)))
                    (setq found (list :selected-row row
                                      :item (emacsvox-eat--dialogue-item
                                             (string-remove-suffix "│" (substring line index)))))))
      found)))

(defun emacsvox-eat--dialogue-field (line column heading)
  "Describe the field on LINE at COLUMN under HEADING.
Only expose an unmasked, visible value to the ordinary edit verifier."
  (let* ((inner (string-prefix-p " │" line))
         (start (if inner 2 1))
         (offset (emacsvox-eat--column-index line column))
         (value (if inner (string-remove-suffix "│" (substring line start))
                  (string-trim-right (substring line start) "[_ ]+")))
         (case-fold-search t)
         (hidden (or (string-match-p
                      (rx word-start (or "password" "passphrase" "passcode" "pin" "secret"
                                         "token" "access code") word-end) heading)
                     (string-match-p (rx string-start (+ (any "*•")) (* blank) string-end) value))))
    (append (list :input (if hidden "Protected field" "Edit field"))
            (when (and (not hidden) offset (<= start offset (+ start (length value))))
              (list :field (substring value 0 (max (length (string-trim-right value)) (- offset start)))
                    :point (- offset start))))))

(defun emacsvox-eat--dialogue-list-row-p (line column)
  "Check for whiptail's cursor at the label in LINE at COLUMN."
  (and (string-match (rx string-start (* blank)
                         (? (or "[ ]" "[*]" "[X]" "( )" "(*)" "(X)") (+ blank))
                         (group (not blank))) line)
       (= (match-beginning 1) column)
       (not (string-match-p (rx (>= 2 "_") (* blank) string-end) line))))

(defun emacsvox-eat--dialogue-display (screen area prior)
  "Describe a whiptail or dialog control in AREA of SCREEN.
Keep the field row from PRIOR when focus moves to a button. This
keeps the field out of the title, the list and the shell result."
  (when-let* ((frame (emacsvox-eat--dialogue-frame screen area)))
    (let* ((box (plist-get frame :box))
           (lines (plist-get frame :lines))
           (first (plist-get frame :first))
           (buttons (plist-get frame :buttons))
           (row (plist-get screen :cursor-row))
           (column (- (plist-get screen :cursor-column) (plist-get frame :left)))
           (line (nth (- row first) lines))
           (button (and (= row buttons) (emacsvox-eat--dialogue-button line column)))
           (start (cl-loop for l in lines for y from first when (string-prefix-p " ┌" l) return y))
           (end (and start (cl-loop for l in lines for y from first
                                    when (string-prefix-p " └" l) return y)))
           (field-row (and (equal box (plist-get prior :box)) (plist-get prior :field-row)))
           (heading (or (emacsvox-eat--dialogue-heading frame (or start field-row row)) ""))
           (control
            (cond
             ((and start end button (not field-row))
              (emacsvox-eat--dialogue-selection screen frame start end))
             ((and start end (= end (+ 2 start)) (= row (1+ start)) (string-prefix-p " │" line))
              (emacsvox-eat--dialogue-field line column heading))
             ((and (not start) (< row buttons) (not (string-blank-p line)))
              (cond
               ((or field-row (not (eq (plist-get screen :cursor-type) :invisible))
                    (string-match-p (rx (>= 2 "_") (* blank) string-end) line))
                (emacsvox-eat--dialogue-field line column heading))
               ((emacsvox-eat--dialogue-list-row-p line column)
                (list :item (emacsvox-eat--dialogue-item line) :selected-row row)))))))
      (append (list :kind 'dialogue :heading heading :button button :box box
                    :field-row (if (plist-get control :input) row field-row))
              (or control (unless button '(:incomplete t)))))))

(defun emacsvox-eat--dialogue-limits (old new activity operation)
  "Find the first occupied cell on each OLD box row below the prompt in NEW.
Only a confirmed return from OPERATION in ACTIVITY can establish limits."
  (when-let* (((memq operation '(accept cancel)))
              (bounds (plist-get activity :box))
              ((< (plist-get new :cursor-row) (car bounds)))
              (prompt (plist-get (plist-get activity :parent) :prompt))
              ((equal prompt (emacsvox-eat--alternate-prompt new))))
    (cons (car bounds)
          (cl-loop for y from (car bounds) to (cdr bounds)
                   collect (string-match "[^ ]" (nth y (plist-get old :rows)))))))

(defun emacsvox-eat--dialogue-row-limit (old new limit width)
  "Check the old drawing from LIMIT onwards in NEW against OLD.
A question can replace a whole row up to WIDTH.  Only release that
row if the last visible cell of the old frame has gone too."
  (cond
   ((or (equal old new)
        (when-let* ((i (emacsvox-eat--column-index old limit))
                    (j (emacsvox-eat--column-index new limit)))
          (equal (substring old i) (substring new j))))
    limit)
   (width
    (let* ((edge (string-trim-right old))
           (x (1- (string-width edge)))
           (i (and (>= x 0) (emacsvox-eat--column-index new x))))
      (when (and i (or (= i (length new))
                       (/= (aref new i) (aref edge (1- (length edge))))))
        width)))))

(defun emacsvox-eat--dialogue-remains (old new box area &optional question)
  "Verify the remaining rows of BOX in AREA against OLD and NEW.
A candidate QUESTION can extend through the old frame to the cursor.
Check the remaining suffix there as well.  Shell replies require the
whole box to stay in place."
  (when-let* ((box)
              ((equal (plist-get old :size) (plist-get new :size)))
              ((emacsvox-eat--same-area-p (emacsvox-eat--application-area old) area))
              (row (plist-get new :cursor-row))
              ((or question (< row (+ (car box) (1- (length (cdr box))))))))
    (let ((column (plist-get new :cursor-column))
          (width (and question (car (plist-get new :size))))
          limits)
      (catch 'uncertain
        (cl-loop for limit in (cdr box) for y from (car box)
                 for a = (nth y (plist-get old :rows))
                 for b = (nth y (plist-get new :rows))
                 do (unless (and limit a b) (throw 'uncertain nil))
                 (when (and (= row y) (> column limit))
                   (unless question (throw 'uncertain nil))
                   (setq limit column))
                 (if-let* ((cut (emacsvox-eat--dialogue-row-limit a b limit width)))
                     (push cut limits)
                   (throw 'uncertain nil)))
        ;; A question can move upwards after a complete repaint. If any
        ;; old cells remain, their vertical position is no longer certain.
        (when (or (not (plist-get old :dialogue-remains))
                  (<= (plist-get old :cursor-row) row)
                  (and width (seq-every-p (lambda (cut) (= cut width)) limits)))
          (cons (car box) (nreverse limits)))))))

(defun emacsvox-eat--dialogue-shell-view (screen &optional bounds)
  "Exclude verified old box cells from a reply or question at BOUNDS.
Keep SCREEN intact for review and all decisions about sending input."
  (if-let* ((box (or bounds (plist-get screen :dialogue-remains))))
      (let ((limits (cdr box))
            (row (plist-get screen :cursor-row))
            (column (plist-get screen :cursor-column)))
        (plist-put
         (copy-sequence screen) :rows
         (cl-loop for line in (plist-get screen :rows) for y from 0
                  for cut = (and (>= y (car box)) limits (emacsvox-eat--column-index line (pop limits)))
                  for visible = (if cut (substring line 0 cut) line)
                  for end = (length (string-trim-right visible))
                  collect (substring visible 0
                                     (if (= y row)
                                         (max end (or (emacsvox-eat--column-index visible column) 0))
                                       end)))))
    screen))

(defun emacsvox-eat--dialogue-operation (activity event action direction)
  "Classify EVENT with ACTION and DIRECTION in dialogue ACTIVITY."
  (cond
   ((eq action 'submit) 'accept)
   ((memq event '(escape 27 3 7)) 'cancel)
   ((and (plist-get activity :field) (memq direction '(left right))) direction)
   ((or direction (memq event '(tab 9 backtab prior next home end))) 'move)
   ((plist-get activity :input) (and (plist-get activity :field) 'edit))
   ((and (characterp event) (>= event 32)) 'move)))

(defun emacsvox-eat--dialogue-result (before after operation)
  "Describe a confirmed dialogue change from BEFORE to AFTER for OPERATION."
  (let ((item (plist-get after :item)) (input (plist-get after :input))
        (button (plist-get after :button)) (heading (plist-get after :heading)))
    (cond
     ((or (memq operation '(open review))
          (and (memq operation '(accept cancel)) (not (equal heading (plist-get before :heading)))))
      (string-join (delq nil (list (unless (string-empty-p heading) heading)
                                   (or item input button)
                                   (and item (eq operation 'review) button))) "\n"))
     ((eq operation 'move)
      (cond
       ((and item (or (not (equal item (plist-get before :item)))
                      (not (equal (plist-get after :selected-row) (plist-get before :selected-row))))) item)
       ((and button (not (equal button (plist-get before :button)))) button)
       ((and input (not (plist-get before :input))) input))))))

(provide 'emacsvox-eat-dialogue)
;;; emacsvox-eat-dialogue.el ends here
