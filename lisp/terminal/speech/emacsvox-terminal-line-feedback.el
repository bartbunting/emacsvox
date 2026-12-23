;;; emacsvox-terminal-line-feedback.el --- Speak local terminal edits  -*- lexical-binding: t; -*-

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

;; Use the ordinary character reader for local deletion.  History uses
;; the same output limits as the terminal and replaces older recalls.

;;; Code:

(require 'emacsvox-advice-editing)
(require 'emacsvox-terminal-line-editing)
(require 'emacsvox-terminal-feedback)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-submission)

(defun emacsvox-terminal--present-line-edit (result text)
  "Announce a confirmed local RESULT using TEXT only for this edit."
  (emacsvox-terminal--remember-line-result result)
  (pcase-exhaustive result
    ((or 'deleted-character 'deleted-text) (emacsvox--present-deletion 'delete-char text))
    ((or 'history 'empty-history)
     (emacsvox-terminal--submit
      (if (eq result 'empty-history) "Empty terminal history input"
        (emacsvox-terminal--bounded-output (emacsvox-terminal--split-screen-rows text)))
      (emacsvox-terminal--facts
       'command-input 'focus-entered 'history-navigation
       '(:command-input-origin history))
      'navigation 'select-object 'replaceable
      (emacsvox-terminal--delivery-key 'history-navigation)))))

(defun emacsvox-terminal--delete-in-draft (target original &rest arguments)
  "Run TARGET's ORIGINAL command with ARGUMENTS and read a local deletion."
  ;; EOF and failed edits must not repeat a previous local deletion.
  (when (eq ems--interactive-fn-name target)
    (emacsvox-terminal--remember-line-result nil))
  (if-let* ((observe (emacsvox-terminal--draft-deletion-observer
                      (or (car arguments) 1) #'emacsvox-terminal--present-line-edit)))
      (emacsvox--deletion-around target original arguments nil observe t)
    (apply original arguments)))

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
  (emacsvox-terminal--recall-draft #'emacsvox-terminal--present-line-edit))

(provide 'emacsvox-terminal-line-feedback)
;;; emacsvox-terminal-line-feedback.el ends here
