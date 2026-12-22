;;; emacsvox-terminal-mux-copy.el --- Copy mode destinations and selection cues  -*- lexical-binding: t; -*-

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

;; Interpret rendered selections and cursor positions shared by tmux and
;; GNU Screen.  Each reader identifies its own copy mode and motion keys.

;;; Code:

(require 'emacsvox-terminal-output)

(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--mux-copy-span (view row line)
  "Return the highlighted range at the copy cursor on ROW in VIEW.
The cursor can be immediately after the selection.  Exclude padding
and any position indicator beyond LINE.  Keep no selected text."
  (when-let* ((start (emacsvox-terminal--snapshot-row-start view row))
              (index (emacsvox-terminal--column-index line (plist-get view :cursor-column)))
              (cursor (+ start index))
              (limit (+ start (length line))))
    (cl-loop for (a b style) in (plist-get view :styles)
             when (and (< a limit) (> b start) (<= a cursor b)
                       (emacsvox-terminal--highlight-signature style))
             return (list row (max 0 (- a start)) (- (min b limit) start)))))

(defun emacsvox-terminal--mux-copy-destination (control unit)
  "Read the UNIT reached in CONTROL at a rendered character boundary.
An Emacs forward word ends just after the word.  A vi end motion
stops on its final character.  A space-delimited word can also
be identified by the blank before it or after it."
  (let* ((line (plist-get control :content))
         (index (and line (emacsvox-terminal--column-index line (plist-get control :column))))
         (target (cond ((not index) nil)
                       ((eq unit 'after-word) (max 0 (1- index)))
                       ((eq unit 'before-space-word) (or (string-match (rx (not blank)) line index) index))
                       ((eq unit 'after-space-word)
                        (if (or (= index (length line)) (memq (aref line index) '(?\s ?\t)))
                            (max 0 (1- (length (string-trim-right (substring line 0 index)))))
                          index))
                       (t index))))
    (cond
     ((or (eq unit 'line) (not target)) (plist-get control :text))
     ((>= target (length line)) "End of line")
     ((eq unit 'character) (aref line target))
     (t
      (let ((pattern (if (memq unit '(space-word before-space-word after-space-word)) (rx (+ (not blank)))
                       (rx (or (+ (any word "_")) (+ (not (any word "_" blank)))))))
            (start 0) result)
        (while (and (<= start target) (string-match pattern line start))
          (setq start (match-end 0))
          (when (<= (match-beginning 0) target (1- start))
            (setq result (emacsvox-terminal--bounded-output (list (match-string 0 line))))))
        (or result (aref line target)))))))

(defun emacsvox-terminal--mux-copy-cue (control prior)
  "Cue only a changed highlight at a selection endpoint in CONTROL.
PRIOR may already show syntax colours or a search match."
  (and (plist-get control :selecting) (plist-get control :span)
       (not (equal (plist-get control :span) (plist-get prior :span)))
       'mark-object))

(provide 'emacsvox-terminal-mux-copy)
;;; emacsvox-terminal-mux-copy.el ends here
