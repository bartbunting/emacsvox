;;; emacsvox-terminal-keys.el --- Interpret terminal input events  -*- lexical-binding: t; -*-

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

;; Decode keys before applying any terminal, application or echo policy.
;; Keep only the action and motion facts when handing off an event.

;;; Code:

(defconst emacsvox-terminal--deletion-actions
  '(backspace delete kill backward-kill delete-or-eof)
  "Actions that may cause a visible deletion.")

(defun emacsvox-terminal--key-action (event basic modifiers)
  "Identify submission and deletion from EVENT, BASIC type and MODIFIERS."
  (cond
   ((or (memq event '(10 13))
        (memq basic '(linefeed return)))
    'submit)
   ((eq event ?\C-d) 'delete-or-eof)
   ((or (memq event '(?\C-w ?\C-u))
        (and (memq 'meta modifiers) (memq basic '(127 backspace))))
    'backward-kill)
   ((or (eq event 127) (eq basic 'backspace)) 'backspace)
   ((memq basic '(delete deletechar)) 'delete)
   ((or (eq event 11)
        (and (memq 'control modifiers) (eq basic ?k))
        (and (memq 'meta modifiers) (eq basic ?d)))
    'kill)))

(defun emacsvox-terminal--key-intent (event count)
  "Classify COUNT copies of EVENT without storing the original key.
Return (ACTION DIRECTION UNIT TAB).  A plain character has no intent."
  ;; Parse modifiers first.  A fresh symbol has no cached basic type yet.
  (let* ((modifiers (and event (event-modifiers event)))
         (basic (and event (event-basic-type event)))
         (action (emacsvox-terminal--key-action event basic modifiers))
         (tab (or (eq event 9) (eq basic 9) (eq basic 'tab)))
         (word (and (or (memq 'meta modifiers)
                        (and (memq 'control modifiers) (memq basic '(left right))))
                    (pcase basic
                      ((or ?b 'left) 'backward)
                      ((or ?f 'right) 'forward))))
         (direction
          (or word
              (pcase event (16 'up) (14 'down) (2 'left) (6 'right) (9 'forward))
              (pcase basic
                ((or 'up 'prior) 'up)
                ((or 'down 'next) 'down)
                ((or 'left 'home) 'left)
                ((or 'right 'end) 'right)
                ('tab 'forward)
                ((or 'backtab 'iso-lefttab) 'backward))))
         (unit (cond ((and (memq event '(up down left right)) (equal count 1)) 'arrow)
                     ((memq event '(?\C-p ?\C-n)) 'history)
                     (word 'word))))
    (when (or action direction tab)
      (list action direction unit tab))))

(provide 'emacsvox-terminal-keys)
;;; emacsvox-terminal-keys.el ends here
