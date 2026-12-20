;;; emacsvox-kmacro.el --- Speech-enable KMacros -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, kmacro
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
;;;   Introduction
;; speech-enables kmacro --- a kbd macro interface

;;  required modules

;;; Code:
(require 'emacsvox-preamble)
(require 'kmacro)

;;;  bind keys 

(global-set-key [f13] 'kmacro-start-macro-or-insert-counter)
(global-set-key [f14] 'kmacro-end-or-call-macro)

;;;  Advice interactive commands

(defun emacsvox-kmacro--start (command icon original args)
  "Give COMMAND's recording cue ICON only if ORIGINAL starts recording with ARGS."
  (let ((starting (and (ems-interactive-p command)
                       (not defining-kbd-macro) (not executing-kbd-macro))))
    (prog1 (apply original args)
      (when (and starting defining-kbd-macro)
        (emacsvox-icon icon)
        (message (if (eq defining-kbd-macro 'append)
                     "Defining kbd macro."
                   "Defining new kbd macro."))))))

(defun emacsvox--advice-kmacro-start-macro-around (original &rest args)
  "Announce a successful start by ORIGINAL with ARGS."
  (emacsvox-kmacro--start 'kmacro-start-macro 'open-object original args))

(advice-add 'kmacro-start-macro :around
            #'emacsvox--advice-kmacro-start-macro-around)

(defun emacsvox--advice-kmacro-start-macro-or-insert-counter-around (original &rest args)
  "Distinguish recording from inserting the counter with ORIGINAL and ARGS."
  (emacsvox-kmacro--start
   'kmacro-start-macro-or-insert-counter 'yank-object original args))

(advice-add 'kmacro-start-macro-or-insert-counter :around
            #'emacsvox--advice-kmacro-start-macro-or-insert-counter-around)

(defun emacsvox-kmacro--second-p ()
  "Check for a second macro without popping the ring as Kmacro does."
  (and kmacro-ring (or last-kbd-macro (cdr kmacro-ring))))

(defvar emacsvox-kmacro--repeating nil
  "Non-nil while the repeat command delegates to the ordinary end or call.")

(defun emacsvox--advice-kmacro-end-or-call-macro-before (arg &rest _)
  "Announce the actual macro operation selected by ARG once."
  (cond
   (defining-kbd-macro
    (when (if emacsvox-kmacro--repeating
              (ems-interactive-p 'kmacro-end-or-call-macro-repeat)
            (ems-interactive-p 'kmacro-end-or-call-macro))
      (unless emacsvox-kmacro--repeating (emacsvox-icon 'close-object))
      (message "Finished defining kbd macro.")))
   ((or (and (eq this-command 'kmacro-view-macro) kmacro-view-last-item)
        (if (consp arg) (emacsvox-kmacro--second-p) last-kbd-macro))
    (emacsvox-icon (if emacsvox-kmacro--repeating 'select-object 'open-object))
    (message "Calling macro."))))

(advice-add 'kmacro-end-or-call-macro :before
            #'emacsvox--advice-kmacro-end-or-call-macro-before)

(defun emacsvox--advice-kmacro-end-or-call-macro-repeat-around (original &rest args)
  "Use the repeat cue when ORIGINAL delegates the operation with ARGS."
  (let ((emacsvox-kmacro--repeating t))
    (apply original args)))

(advice-add 'kmacro-end-or-call-macro-repeat :around
            #'emacsvox--advice-kmacro-end-or-call-macro-repeat-around)

(defun emacsvox--advice-kmacro-edit-macro-repeat-after (&rest _)
  "speak."
  (when (ems-interactive-p 'kmacro-edit-macro-repeat)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(advice-add 'kmacro-edit-macro-repeat :after
            #'emacsvox--advice-kmacro-edit-macro-repeat-after)

(defun emacsvox--advice-kmacro-call-ring-2nd-repeat-before (&rest _)
  "Announce the second macro only if the ring has one."
  (when (and (ems-interactive-p 'kmacro-call-ring-2nd-repeat)
             (emacsvox-kmacro--second-p))
    (message "Calling second macro from ring.")))

(advice-add 'kmacro-call-ring-2nd-repeat :before
            #'emacsvox--advice-kmacro-call-ring-2nd-repeat-before)

(defun emacsvox--advice-kmacro-call-macro-around (orig-fun &rest args)
  "Speech-enabled by emacsvox."
  (let ((emacsvox-speak-messages nil))
    (apply orig-fun args)))

(advice-add 'kmacro-call-macro :around
            #'emacsvox--advice-kmacro-call-macro-around)

(defun emacsvox--advice-kmacro-call-last-kbd-macro-around
    (orig-fun &rest args)
  "Speech-enabled by emacsvox."
  (let ((emacsvox-speak-messages t))
    (apply orig-fun args)))

(advice-add 'call-last-kbd-macro :around
            #'emacsvox--advice-kmacro-call-last-kbd-macro-around)

(provide 'emacsvox-kmacro)

;;; emacsvox-kmacro.el ends here
