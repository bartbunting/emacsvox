;;; emacsvox-terminal-dialogue.el --- Read focused controls in terminal dialogues  -*- lexical-binding: t; -*-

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

(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-coverage)
(require 'emacsvox-terminal-output)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--dialogue-frame (screen area)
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
              (lines (emacsvox-terminal--list-slice rows (1+ top) (1+ buttons)))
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

(defun emacsvox-terminal--dialogue-button (line column)
  "Return the button at COLUMN in LINE, relative to the frame."
  (let ((index (emacsvox-terminal--column-index line column))
        (pos 0) result)
    (while (and index (not result) (string-match (rx "<" (group (+ (not (any "<>")))) ">") line pos))
      (setq pos (match-end 0))
      (when (<= (match-beginning 0) index (1- pos))
        (let ((name (string-trim (match-string 1 line))))
          (unless (string-empty-p name)
            (setq result (concat (if (string-equal-ignore-case name "ok") "OK" name) " button"))))))
    result))

(defun emacsvox-terminal--dialogue-heading (frame stop)
  "Read the title and first paragraph of FRAME before row STOP."
  (let ((title (plist-get frame :title)) question)
    (cl-loop for line in (plist-get frame :lines) for y from (plist-get frame :first)
             for trimmed = (string-trim line)
             until (or (>= y stop) (string-match-p (rx string-start (any "┌└│")) trimmed)
                       (string-match-p (rx (>= 2 "_") string-end) trimmed)
                       (and question (string-empty-p trimmed)))
             unless (string-empty-p trimmed) do (push trimmed question))
    (emacsvox-terminal--bounded-output
     (append (unless (string-empty-p title) (list title))
             (when question (list (string-join (nreverse question) " ")))))))

(defun emacsvox-terminal--dialogue-item (line)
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

(defun emacsvox-terminal--dialogue-selection (screen frame start end)
  "Find a unique highlighted label between START and END in FRAME.
Compare the background or inverse video with the gap beside each
label. This ignores the differently coloured hotkeys on every row."
  (let ((styles (emacsvox-terminal--style-cells screen))
        (starts (emacsvox-terminal--row-start-offsets (plist-get screen :text)))
        (inset (plist-get frame :left)) found)
    (catch 'ambiguous
      (cl-loop for line in (plist-get frame :lines) for row from (plist-get frame :first)
               when (< start row end)
               do (when-let* (((string-match (rx string-start (* blank) "│" (* blank)
                                                 (group (not (any " │")))) line))
                              (index (match-beginning 1))
                              (offset (+ (aref starts row) inset index))
                              (style (emacsvox-terminal--highlight-signature (aref styles offset)))
                              ((not (equal style (emacsvox-terminal--highlight-signature
                                                  (aref styles (1- offset)))))))
                    (when found (throw 'ambiguous '(:incomplete t)))
                    (setq found (list :selected-row row
                                      :item (emacsvox-terminal--dialogue-item
                                             (string-remove-suffix "│" (substring line index)))))))
      found)))

(defun emacsvox-terminal--dialogue-field (line column heading)
  "Describe the field on LINE at COLUMN under HEADING.
Only expose an unmasked, visible value to the ordinary edit verifier."
  (let* ((inner (string-prefix-p " │" line))
         (start (if inner 2 1))
         (offset (emacsvox-terminal--column-index line column))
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

(defun emacsvox-terminal--dialogue-list-row-p (line column)
  "Check for whiptail's cursor at the label in LINE at COLUMN."
  (and (string-match (rx string-start (* blank)
                         (? (or "[ ]" "[*]" "[X]" "( )" "(*)" "(X)") (+ blank))
                         (group (not blank))) line)
       (= (match-beginning 1) column)
       (not (string-match-p (rx (>= 2 "_") (* blank) string-end) line))))

(defun emacsvox-terminal--dialogue-display (screen area evidence)
  "Describe a whiptail or dialog control in AREA of SCREEN.
Keep the field row from EVIDENCE when focus moves to a button.
Exclude the field from the title, the list and the shell result."
  (when-let* ((frame (emacsvox-terminal--dialogue-frame screen area)))
    (let* ((prior (plist-get evidence :previous))
           (box (plist-get frame :box))
           (lines (plist-get frame :lines))
           (first (plist-get frame :first))
           (buttons (plist-get frame :buttons))
           (row (plist-get screen :cursor-row))
           (column (- (plist-get screen :cursor-column) (plist-get frame :left)))
           (line (nth (- row first) lines))
           (button (and (= row buttons) (emacsvox-terminal--dialogue-button line column)))
           (start (cl-loop for l in lines for y from first when (string-prefix-p " ┌" l) return y))
           (end (and start (cl-loop for l in lines for y from first
                                    when (string-prefix-p " └" l) return y)))
           (field-row (and (equal box (plist-get prior :box)) (plist-get prior :field-row)))
           (heading (or (emacsvox-terminal--dialogue-heading frame (or start field-row row)) ""))
           (control
            (cond
             ((and start end button (not field-row))
              (emacsvox-terminal--dialogue-selection screen frame start end))
             ((and start end (= end (+ 2 start)) (= row (1+ start)) (string-prefix-p " │" line))
              (emacsvox-terminal--dialogue-field line column heading))
             ((and (not start) (< row buttons) (not (string-blank-p line)))
              (cond
               ((or field-row (emacsvox-terminal--visible-cursor-p screen)
                    (string-match-p (rx (>= 2 "_") (* blank) string-end) line))
                (emacsvox-terminal--dialogue-field line column heading))
               ((emacsvox-terminal--dialogue-list-row-p line column)
                (list :item (emacsvox-terminal--dialogue-item line) :selected-row row)))))))
      (append (list :kind 'dialogue :heading heading :button button :box box
                    :field-row (if (plist-get control :input) row field-row)
                    :private-output (or (plist-get control :input) field-row))
              (or control (unless button '(:incomplete t)))))))

(defun emacsvox-terminal--dialogue-limits (old new activity operation)
  "Find OLD box cells beside or below the returning shell in NEW.
After OPERATION in ACTIVITY, check the calling prompt up to the first
occupied cell.  The shared coverage check must still verify every suffix."
  (when-let* (((not (plist-get old :covered-rows)))
              ((memq operation '(accept cancel)))
              (bounds (plist-get activity :box))
              ((<= (plist-get new :cursor-row) (cdr bounds)))
              (prompt (plist-get (plist-get activity :parent) :prompt))
              (limits (cons (car bounds)
                            (cl-loop for y from (car bounds) to (cdr bounds)
                                     collect (string-match "[^ ]" (nth y (plist-get old :rows)))))))
    (when (equal prompt (emacsvox-terminal--alternate-prompt (emacsvox-terminal--uncovered-view new limits)))
      limits)))

(defun emacsvox-terminal--dialogue-operation (activity event action direction)
  "Classify EVENT with ACTION and DIRECTION in dialogue ACTIVITY."
  (cond
   ((eq action 'submit) 'accept)
   ((memq event '(escape 27 3 7)) 'cancel)
   ((and (plist-get activity :field) (memq direction '(left right))) direction)
   ((or direction (memq event '(tab 9 backtab prior next home end))) 'move)
   ((plist-get activity :input) (and (plist-get activity :field) 'edit))
   ((and (characterp event) (>= event 32)) 'move)))

(defun emacsvox-terminal--dialogue-result (before after operation)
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

(defun emacsvox-terminal--dialogue-prompt-position (activity row end)
  "Allow the prompt at ROW to return at END after a bottom-row scroll."
  (= row end (1- (plist-get (plist-get activity :area) :bottom))))

(defun emacsvox-terminal--dialogue-describe (activity _screen)
  "Return the title and focused control in ACTIVITY for explicit review."
  (list :text (emacsvox-terminal--dialogue-result nil activity 'review)))

(provide 'emacsvox-terminal-dialogue)
;;; emacsvox-terminal-dialogue.el ends here
