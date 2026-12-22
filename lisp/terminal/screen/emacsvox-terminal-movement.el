;;; emacsvox-terminal-movement.el --- Terminal cursor and scroll feedback  -*- lexical-binding: t; -*-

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

;; Compare the requested movement with the rendered change.  When both
;; agree, identify the character, word, history entry or newly exposed row.

;;; Code:

(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-layout)

(eval-when-compile (require 'cl-lib))

(declare-function tts-char-to-speech "tts-speak" (char))

(defun emacsvox-terminal--single-shell-step-p (navigation old new)
  "Whether NAVIGATION moved one cell within a known shell input from OLD to NEW.
The caller has already checked that only the cursor moved.  Require
the original edit boundary and agreement between cells and characters."
  (when-let* (((eq (plist-get navigation :unit) 'arrow))
              ((eql (plist-get navigation :count) 1))
              (step (pcase (plist-get navigation :direction) ('left -1) ('right 1)))
              ((not (or (plist-get navigation :ambiguous) (plist-get navigation :cursor-past-margin)
                        (plist-get new :cursor-past-margin) (plist-get new :reader-field)
                        (plist-get new :mux-control))))
              (row (plist-get navigation :input-start-row))
              (column (plist-get navigation :cursor-column))
              (offset (plist-get navigation :cursor-offset))
              (start (plist-get navigation :input-row-offset)))
    (and (eql row (plist-get navigation :cursor-row))
         (eql row (plist-get old :cursor-row)) (eql row (plist-get new :cursor-row))
         (eql column (plist-get old :cursor-column)) (eql (+ column step) (plist-get new :cursor-column))
         (eql offset (plist-get old :cursor-offset)) (eql (+ offset step) (plist-get new :cursor-offset))
         (equal (plist-get old :layout) (plist-get new :layout))
         (eql start (emacsvox-terminal--shell-input-start new)))))

(defun emacsvox-terminal--arrow-scroll-area (snapshot policy)
  "Locate the document bounds for a generic scroll in SNAPSHOT.
Respect POLICY inside recognised windows.  Elsewhere a
single verified shift can be useful even in an unknown application."
  (unless (plist-get snapshot :activity)
    (let ((area (emacsvox-terminal--application-area snapshot)))
      (if (or (plist-get area :window) (plist-get area :layout))
          (and (emacsvox-terminal--alternate-feedback-p policy area) area)
        (list :top 0 :bottom (cdr (plist-get snapshot :size)))))))

(defun emacsvox-terminal--arrow-scroll-row (diff snapshot policy)
  "Return the row exposed by a vertical arrow in DIFF and SNAPSHOT under POLICY.
Require a stationary cursor on the last application row."
  (when-let* ((navigation (plist-get diff :navigation))
              ((eq (plist-get navigation :unit) 'arrow))
              ((equal (plist-get navigation :count) 1))
              ((not (plist-get navigation :ambiguous)))
              ((plist-get diff :text-changed))
              ((not (plist-get diff :size-changed)))
              ((not (plist-get diff :alternate-screen-changed)))
              (height (cdr (plist-get snapshot :size)))
              (area (emacsvox-terminal--arrow-scroll-area snapshot policy))
              (prompt (1- (plist-get area :bottom)))
              ((>= (- prompt (plist-get area :top)) 3))
              ((not (or (plist-get diff :prompt-output)
                        (plist-get diff :command-completed))))
              ((equal prompt (plist-get navigation :cursor-row)))
              ((equal prompt (plist-get diff :old-cursor-row)))
              ((equal prompt (plist-get snapshot :cursor-row)))
              (old (plist-get diff :old-rows))
              (new (plist-get snapshot :rows))
              ((= height (length old) (length new)))
              (direction (plist-get navigation :direction))
              ((memq direction '(up down))))
    (emacsvox-terminal--exposed-row (emacsvox-terminal--document-rows area old)
                                    (emacsvox-terminal--document-rows area new)
                                    direction)))

(defun emacsvox-terminal--main-screen-navigation-text (diff snapshot)
  "Return conservative terminal editing feedback for DIFF and SNAPSHOT.
Left and right movement name the rendered character reached.  Word movement
returns the exact rendered span crossed.  Up and down movement return the
resulting rendered input or history row without its observed prompt prefix."
  (when-let* ((navigation (plist-get diff :navigation))
              ((not (plist-get navigation :ambiguous)))
              ((or (not (plist-get snapshot :alternate-screen))
                   (plist-get diff :history-start)
                   (emacsvox-terminal--alternate-horizontal-p navigation diff snapshot)))
              ((not (plist-get diff :size-changed)))
              ((not (plist-get diff :alternate-screen-changed)))
              (direction (plist-get navigation :direction))
              (old-row (plist-get navigation :cursor-row))
              (old-column (emacsvox-terminal--navigation-coordinate navigation :cursor-column))
              (new-row (plist-get snapshot :cursor-row))
              (new-column (emacsvox-terminal--navigation-coordinate snapshot :cursor-column)))
    (pcase direction
      ((or 'left 'right 'forward 'backward)
       (when (and
              (plist-get diff :cursor-moved)
              (emacsvox-terminal--coordinate-direction-p
               (if (memq direction '(left backward)) 'backward 'forward)
               old-row old-column new-row new-column))
         (let* ((text (plist-get snapshot :text))
                (offset (emacsvox-terminal--navigation-coordinate snapshot :cursor-offset))
                (old-offset (emacsvox-terminal--navigation-coordinate navigation :cursor-offset))
                (word-movement-p (eq (plist-get navigation :unit) 'word))
                (wrap-limit (plist-get navigation :wrap-limit))
                (word
                 (and word-movement-p
                      (integerp old-offset)
                      (integerp offset)
                      (<= 0 old-offset (length text))
                      (<= 0 offset (length text))
                      (< (min old-offset offset) (max old-offset offset))
                      (string-trim
                       (substring
                        text (min old-offset offset) (max old-offset offset)))))
                (character
                 (and (integerp offset)
                      (< -1 offset (length text))
                      (aref text offset))))
           (cond
            ((and word (not (string-empty-p word)))
             (emacsvox-terminal--bounded-output
              (if (and wrap-limit (/= old-row new-row)
                       (not (plist-get diff :text-changed))
                       (<= (min old-row wrap-limit) new-row (max old-row wrap-limit)))
                  (list (string-replace "\n" "" word))
                (emacsvox-terminal--split-screen-rows word))))
            (word-movement-p nil)
            ;; A full grid can include a separator before a blank row
            ;; or status bar even when the command ends at the cursor.
            ((or (plist-get snapshot :cursor-past-margin)
                 (and (integerp offset) (= offset (length text)))
                 (and (eq character ?\n)
                      (or (plist-get snapshot :alternate-screen)
                          (emacsvox-terminal--shell-editing-row-p snapshot))))
             "End of terminal row")
            (character
             (or (and (fboundp 'tts-char-to-speech) (tts-char-to-speech character))
                 (char-to-string character)))))))
      ((or 'up 'down)
       (when-let* ((rows (plist-get snapshot :rows))
                   ((< -1 new-row (length rows)))
                   (row-text (nth new-row rows))
                   (old-rows (plist-get diff :old-rows))
                   (old-row-text
                    (and (integerp old-row)
                         (< -1 old-row (length old-rows))
                         (nth old-row old-rows)))
                   (input-row-offset (or (plist-get diff :history-start)
                                         (plist-get navigation :input-row-offset)))
                   (input-start-row (if (plist-get diff :history-start) new-row
                                      (plist-get navigation :input-start-row)))
                   ((or
                     (and
                      (plist-get diff :cursor-moved)
                      (emacsvox-terminal--coordinate-direction-p
                       direction old-row old-column new-row new-column))
                     (not (equal old-row-text row-text)))))
         (let ((input
                (if (and (integerp input-start-row)
                         (= input-start-row old-row new-row)
                         (integerp input-row-offset)
                         (<= 0 input-row-offset (length row-text)))
                    (substring row-text input-row-offset)
                  row-text)))
           (or (emacsvox-terminal--bounded-output (list input))
               "Empty terminal input")))))))

(provide 'emacsvox-terminal-movement)
;;; emacsvox-terminal-movement.el ends here
