;;; emacsvox-eterm-input.el --- Observe Emacs Term input  -*- lexical-binding: t; -*-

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

;; Term encodes keys in character mode and passes a complete draft to
;; its chosen sender in line mode.  Observe each at the point of dispatch.

;;; Code:

(require 'emacsvox-eterm-hooks)

(defvar term-input-sender)

(defun emacsvox-eterm--input-ready-p ()
  "Whether the active Term process accepts ordinary input."
  (and (emacsvox-terminal--attached-p emacsvox-eterm--adapter)
       (not emacsvox-terminal--secure-input-active-p)
       (not (emacsvox-terminal--protected-row-p))
       emacsvox-terminal--active-process
       (eq (get-buffer-process (current-buffer)) emacsvox-terminal--active-process)))

(defun emacsvox-eterm--raw-key-p ()
  "Recognise commands that forward the current event to Term."
  (and (term-in-char-mode)
       last-command-event
       (memq this-command
             '(term-send-raw term-send-raw-meta emacsvox-eterm-maybe-send-raw
               term-send-left term-send-right term-send-up term-send-down
               term-send-ctrl-left term-send-ctrl-right term-send-ctrl-up term-send-ctrl-down
               term-send-home term-send-end term-send-prior term-send-next
               term-send-insert term-send-del term-send-backspace))))

(defun emacsvox-eterm--send-raw (original chars)
  "Let ORIGINAL send CHARS unchanged, observing keyboard input and pastes."
  (cond
   ((not (emacsvox-eterm--input-ready-p)) (funcall original chars))
   ((and (memq this-command '(term-paste term-mouse-paste term--xterm-paste
                              emacsvox-eterm-paste-register))
         (stringp chars) (not (string-empty-p chars)))
    (emacsvox-terminal--prepare-paste chars)
    (prog1 (funcall original chars)
      ;; The register command already plays the yank icon.
      (when (and (not (eq this-command 'emacsvox-eterm-paste-register))
                 (emacsvox-terminal--foreground-p))
        (emacsvox-terminal--present-paste))))
   ((emacsvox-eterm--raw-key-p)
    (emacsvox-terminal--deliver-input 1 last-command-event (lambda () (funcall original chars))))
   (t (funcall original chars))))

(defun emacsvox-eterm--send-input (original)
  "Observe the draft ORIGINAL actually submits, including recalled input."
  (if (not (emacsvox-eterm--input-ready-p))
      (funcall original)
    (let* ((sender term-input-sender)
           (term-input-sender
            (lambda (process input)
              (if (term-in-line-mode)
                  (emacsvox-terminal--deliver-line input (lambda () (funcall sender process input)))
                ;; Switching back to character mode transfers the draft
                ;; without a newline.  Suppress its echo until Return.
                (emacsvox-terminal--prepare-paste input)
                (funcall sender process input)))))
      (funcall original))))

(advice-add 'term-send-raw-string :around #'emacsvox-eterm--send-raw)
(advice-add 'term-send-input :around #'emacsvox-eterm--send-input)

(provide 'emacsvox-eterm-input)
;;; emacsvox-eterm-input.el ends here
