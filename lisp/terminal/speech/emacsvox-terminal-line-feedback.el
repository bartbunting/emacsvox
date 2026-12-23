;;; emacsvox-terminal-line-feedback.el --- Speak terminal input commands and edits  -*- lexical-binding: t; -*-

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

;; Use the ordinary character reader for local deletion.  Read the
;; supplied prompt, history or yank text within terminal output limits.
;; The adapter chooses which paste commands can report text.

;;; Code:

(require 'emacsvox-advice-editing)
(require 'emacsvox-terminal-line-editing)
(require 'emacsvox-terminal-output)
(require 'emacsvox-terminal-submission)

(defun emacsvox-terminal--present-mode (mode)
  "Announce a common input MODE or the adapter's descriptive string."
  (emacsvox-terminal--submit
   (pcase-exhaustive mode
     ('char "Character input mode")
     ('semi-char "Semi-character input mode")
     ('line "Line input mode")
     ((pred stringp) mode))
   (emacsvox-terminal--facts 'command-interaction 'state-changed)
   'state-change 'button))

(defun emacsvox-terminal--present-prompt-navigation (line)
  "Announce the visible LINE reached by explicit shell prompt navigation."
  (emacsvox-terminal--submit
   (or (emacsvox-terminal--bounded-output (list line)) "Blank terminal prompt line")
   (emacsvox-terminal--facts 'command-prompt 'focus-entered 'prompt-navigation)
   'navigation 'item 'replaceable
   (emacsvox-terminal--delivery-key 'prompt-navigation)))

(defun emacsvox-terminal--present-paste (&optional label text)
  "Read bounded keyboard yank TEXT or announce LABEL for a paste."
  (emacsvox-terminal--submit
   (or (and (stringp text)
            (emacsvox-terminal--bounded-output
             (split-string (substring-no-properties text) "\n" nil)))
       label "Pasted terminal input")
   (emacsvox-terminal--facts
    'command-input 'object-changed nil '(:command-input-origin copied))
   'edit 'yank-object))

(defun emacsvox-terminal--present-protected-input (status)
  "Announce protected input STATUS without any prompt or input text."
  (pcase-let ((`(,text ,event ,icon)
               (pcase-exhaustive status
                 ('requested '("Protected input requested" state-changed ask-short-question))
                 ('sent '("Secure terminal input sent" operation-completed task-done))
                 ('cancelled '("Secure terminal input cancelled" state-changed close-object)))))
    (emacsvox-terminal--submit
     text (emacsvox-terminal--facts 'command-interaction event) 'state-change icon)))

(defun emacsvox-terminal--present-line-edit (result text)
  "Announce a confirmed local RESULT using TEXT only for this edit."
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
  (if-let* (((eq ems--interactive-fn-name target))
            (observe (emacsvox-terminal--draft-deletion-observer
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
