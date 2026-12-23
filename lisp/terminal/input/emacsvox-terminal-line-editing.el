;;; emacsvox-terminal-line-editing.el --- Feedback for editable terminal input  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; The line editor chooses between a local edit and an action such as
;; sending EOF.  Keep the native command and observe only the text it
;; actually removes from editable input.
;; A recalled command is also local input, separate from the prompt
;; and any status row below the editor.

;;; Code:

(require 'emacsvox-advice-editing)
(require 'emacsvox-terminal-frontier)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-submission)

(defun emacsvox-terminal--delete-in-draft (target original &rest arguments)
  "Report a local character deletion by TARGET through ORIGINAL.
Pass ARGUMENTS unchanged.  At a boundary the editor handles EOF or
reports the error itself.  A signed count must fit inside the draft."
  (let ((draft (emacsvox-terminal--draft-at-point))
        (count (or (car arguments) 1))
        (generation emacsvox-terminal--generation))
    (if (and draft (integerp count) (/= count 0)
             (<= (car draft) (+ (point) count) (cdr draft))
             (emacsvox-terminal--live-foreground-p)
             (not (emacsvox-terminal--draft-protected-p)))
        (emacsvox--deletion-around
         target original arguments nil
         (lambda (text)
           (when (and (eql generation emacsvox-terminal--generation)
                      (not (emacsvox-terminal--draft-protected-p)))
             (emacsvox-terminal--remember-line-tab nil)
             (emacsvox--present-deletion 'delete-char text)))
         t)
      (apply original arguments))))

(defun emacsvox-terminal--history-navigation-around (original &rest arguments)
  "Run history command ORIGINAL with ARGUMENTS and keep its counter visible.
The recalled input gets its own announcement.  Silence just the history
counter and the message about restoring the draft."
  (let ((ems--message-filter
         (concat "\\`\\(?:History item: [0-9]+\\|Input restored\\)\\'"
                 (when ems--message-filter
                   (concat "\\|" ems--message-filter)))))
    (apply original arguments)))

(defun emacsvox-terminal--present-history ()
  "Read the editable line selected by terminal history navigation."
  (when-let* (((not (emacsvox-terminal--draft-protected-p)))
              (draft (emacsvox-terminal--draft-bounds))
              (text (string-trim-right
                     (buffer-substring-no-properties (car draft) (cdr draft)))))
    (emacsvox-terminal--remember-line-tab nil)
    (emacsvox-terminal--submit
     (if (string-empty-p text) "Empty terminal history input"
       (emacsvox-terminal--bounded-output (emacsvox-terminal--split-screen-rows text)))
     (emacsvox-terminal--facts
      'command-input 'focus-entered 'history-navigation
      '(:command-input-origin history))
     'navigation 'select-object 'replaceable
     (emacsvox-terminal--delivery-key 'history-navigation))))

(provide 'emacsvox-terminal-line-editing)
;;; emacsvox-terminal-line-editing.el ends here
