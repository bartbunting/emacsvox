;;; emacsvox-eterm-review.el --- Review the live Term buffer  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Eterm, Terminal emulation, Spoken Output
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

;; Read at the independent pointer using the usual line, word and
;; character readers.  The C-t commands do not send navigation keys
;; to the child.  Pasting register text is an explicit input command.

;;; Code:

(require 'emacsvox-eterm-pointer)
(require 'emacsvox-terminal-review)
(require 'emacsvox-terminal-frontier)

(defvar emacsvox-eterm-keymap)
(defvar eterm-char-mode)
(defvar term-home-marker)

(ems-generate-switcher
 'emacsvox-eterm-toggle-pointer-mode 'emacsvox-eterm-pointer-mode
 "Toggle whether the live pointer stays independent when output arrives.
When off, the pointer follows the program cursor.  With a prefix argument,
also use the new setting for future Term buffers.")

(defun emacsvox-eterm-speak-cursor ()
  "Speak the position of the program cursor."
  (interactive)
  (let ((cell (emacsvox-eterm-position-to-coordinates
               (or (emacsvox-eterm--cursor) (point)))))
    (message "Cursor at row %d column %d" (cdr cell) (car cell))))

(defun emacsvox-eterm-speak-pointer ()
  "Speak the zero-based row and column of the live pointer."
  (interactive)
  (let ((cell (emacsvox-eterm-position-to-coordinates emacsvox-eterm-pointer)))
    (message "Pointer at row %d column %d" (cdr cell) (car cell))))

(defun emacsvox-eterm-speak-screen (&optional flag)
  "Read from the live pointer to the end of the buffer.
With prefix argument FLAG, read from the top of the screen to the pointer."
  (interactive "P")
  (if flag
      (emacsvox-speak-region term-home-marker emacsvox-eterm-pointer)
    (emacsvox-speak-region emacsvox-eterm-pointer (point-max))))

(defun emacsvox-eterm-speak-pointer-line ()
  "Speak the line the pointer is on."
  (interactive)
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (emacsvox-speak-line)))

(defun emacsvox-eterm-speak-pointer-word ()
  "Read the word at the live pointer."
  (interactive)
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (emacsvox-speak-word nil)))

(defun emacsvox-eterm-speak-pointer-char (&optional prefix)
  "Read the character at the live pointer.
Pass PREFIX to `emacsvox-speak-char'."
  (interactive "P")

  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (emacsvox-speak-char prefix)))

(defun emacsvox-eterm-pointer-to-cursor ()
  "Move the pointer to the cursor."
  (interactive)
  (emacsvox-eterm--place-pointer (or (emacsvox-eterm--cursor) (point)))
  (when (called-interactively-p 'interactive)
    (emacsvox-icon 'large-movement)
    (emacsvox-eterm-speak-cursor)))

(defun emacsvox-eterm-pointer-to-top ()
  "Move the pointer to the top of the screen."
  (interactive)
  (emacsvox-eterm--place-pointer term-home-marker)
  (when (called-interactively-p 'interactive)
    (emacsvox-icon 'large-movement)
    (emacsvox-eterm-speak-pointer-line)))

(defun emacsvox-eterm-pointer-to-bottom ()
  "Move the pointer to the end of the Term buffer."
  (interactive)
  (emacsvox-eterm--place-pointer (point-max))
  (when (called-interactively-p 'interactive)
    (emacsvox-icon 'large-movement)
    (emacsvox-eterm-speak-pointer-line)))

(defun emacsvox-eterm--step-and-read (unit count)
  "Move by COUNT steps of UNIT and announce the destination or boundary."
  (let ((boundary (emacsvox-eterm--step-pointer unit count)))
    (if boundary
        (emacsvox-terminal--submit-review
         (if (eq boundary :first) "Top of screen" "Bottom of screen") 'output-navigation)
      (pcase unit
        ('line (emacsvox-eterm-speak-pointer-line))
        ('word (emacsvox-eterm-speak-pointer-word))
        ('char (tts-stop) (emacsvox-eterm-speak-pointer-char t))))))

(defun emacsvox-eterm-pointer-up (count)
  "Move the live pointer up COUNT lines and read the destination."
  (interactive "p")
  (emacsvox-eterm--step-and-read 'line (- (or count 1))))

(defun emacsvox-eterm-pointer-down (count)
  "Move the live pointer down COUNT lines and read the destination."
  (interactive "p")
  (emacsvox-eterm--step-and-read 'line (or count 1)))

(defun emacsvox-eterm-pointer-left (count)
  "Move the live pointer left COUNT characters and read the destination."
  (interactive "p")
  (emacsvox-eterm--step-and-read 'char (- (or count 1))))

(defun emacsvox-eterm-pointer-right (count)
  "Move the live pointer right COUNT characters and read the destination."
  (interactive "p")
  (emacsvox-eterm--step-and-read 'char (or count 1)))

(defun emacsvox-eterm-pointer-to-right-edge ()
  "Move the pointer to the right edge."
  (interactive)
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (end-of-line)
    (emacsvox-eterm--place-pointer (point))
    (when (called-interactively-p 'interactive)
      (tts-stop)
      (emacsvox-icon 'right)
      (emacsvox-speak-char t))))

(defun emacsvox-eterm-pointer-to-left-edge ()
  "Move the pointer to the left edge."
  (interactive)
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (forward-line 0)
    (emacsvox-eterm--place-pointer (point))
    (when (called-interactively-p 'interactive)
      (tts-stop)
      (emacsvox-icon 'left)
      (emacsvox-speak-char t))))

(defun emacsvox-eterm-pointer-backward-word (count)
  "Move the live pointer back COUNT words and read the destination."
  (interactive "p")
  (emacsvox-eterm--step-and-read 'word (- (or count 1))))

(defun emacsvox-eterm-pointer-forward-word (count)
  "Move the live pointer forward COUNT words and read the destination."
  (interactive "p")
  (emacsvox-eterm--step-and-read 'word (or count 1)))

(defun emacsvox-eterm-goto-line (line)
  "Move the live pointer to zero-based screen row LINE and read it."
  (interactive "nGo to line: ")
  (emacsvox-eterm--place-pointer (emacsvox-eterm-coordinates-to-position (cons 0 line)))
  (emacsvox-icon 'large-movement)
  (emacsvox-eterm-speak-pointer-line))

(defun emacsvox-eterm-search-forward ()
  "Search forward on the terminal."
  (interactive)
  (emacsvox-eterm-search 1))

(defun emacsvox-eterm-search-backward ()
  "Search backward on the terminal."
  (interactive)
  (emacsvox-eterm-search -1))

(defun emacsvox-eterm-search (direction)
  "Find text in DIRECTION from the live pointer and read the matching line."
  (let ((text (read-from-minibuffer "Enter search string: ")))
    (if (emacsvox-eterm--find-text text direction)
        (progn
          (emacsvox-icon 'search-hit)
          (emacsvox-eterm-speak-pointer-line))
      (emacsvox-icon 'search-miss)
      (message "%s not found" text))))

(defun emacsvox-eterm--move-to-highlight (count)
  "Move the review pointer by COUNT highlighting changes and read its line."
  (if-let* ((start (marker-position emacsvox-eterm-pointer))
            (found (emacsvox-eterm--color-change start count)))
      (progn
        (emacsvox-eterm--place-pointer found)
        (emacsvox-icon 'large-movement)
        (emacsvox-eterm-speak-pointer-line))
    (message "No color change found on the screen")))

(defun emacsvox-eterm-pointer-to-next-color-change (&optional count)
  "Move the live pointer forward by COUNT changes in highlighting."
  (interactive "p")
  (emacsvox-eterm--move-to-highlight (or count 1)))

(defun emacsvox-eterm-pointer-to-previous-color-change (&optional count)
  "Move the live pointer back by COUNT changes in highlighting."
  (interactive "p")
  (emacsvox-eterm--move-to-highlight (- (or count 1))))

(defvar-local emacsvox-eterm-review-p nil
  "T if eterm is in review mode.
In review mode, you can move around the terminal and listen to parts of it.
Do not set this variable by hand.
Use \\[emacsvox-eterm-toggle-review].")

(defvar-local emacsvox-eterm--previous-map nil
  "Local override and its scope before dedicated Term review.")

(defun emacsvox-eterm--leave-review ()
  "Release this buffer's review override, restoring its earlier scope."
  (when emacsvox-eterm-review-p
    (if (car emacsvox-eterm--previous-map)
        (setq-local overriding-local-map (cdr emacsvox-eterm--previous-map))
      (kill-local-variable 'overriding-local-map))
    (setq emacsvox-eterm--previous-map nil emacsvox-eterm-review-p nil)))

(defun emacsvox-eterm-toggle-review ()
  "Toggle live pointer review in Term character mode.
Use the review keys without a prefix.  Press q to resume ordinary input."
  (interactive)
  (unless eterm-char-mode
    (user-error "Switch to Term character mode for live pointer review"))
  (cond
   (emacsvox-eterm-review-p
    (emacsvox-eterm--leave-review)
    (setq mode-line-process '("char"))
    (message "Terminal character mode"))
   (t
    ;; Term identifies character mode by its local map.  Replacing it
    ;; would make Term save everything after the cursor as a line draft.
    (setq emacsvox-eterm--previous-map
          (cons (local-variable-p 'overriding-local-map) overriding-local-map))
    (setq-local overriding-local-map emacsvox-eterm-keymap)
    (setq emacsvox-eterm-review-p t mode-line-process '("review"))
    (message "Terminal review. Press q to return to character mode")))
  (emacsvox-icon (if emacsvox-eterm-review-p 'on 'off)))

(defun emacsvox-eterm-set-marker ()
  "Mark the live pointer position for copying or defining a region."
  (interactive)
  (let ((cell (emacsvox-eterm--mark-pointer)))
    (when (called-interactively-p 'interactive)
      (emacsvox-icon 'mark-object)
      (tts-stop)
      (message "Set Term mark at row %d column %d" (cdr cell) (car cell)))))

(defun emacsvox-eterm--marked-text ()
  "Return visible text between the live pointer and Term review mark."
  (when (or emacsvox-terminal--secure-input-active-p (emacsvox-terminal--protected-row-p))
    (user-error "Terminal review is unavailable during secure input"))
  (let ((start (min emacsvox-eterm-marker emacsvox-eterm-pointer))
        (end (max emacsvox-eterm-marker emacsvox-eterm-pointer)))
    (car (emacsvox-terminal--display-content start end nil))))

(defun emacsvox-eterm-kill-ring-save-region ()
  "Copy visible text between the Term mark and live pointer to the kill ring."
  (interactive)
  (let ((text (emacsvox-eterm--marked-text)))
    (kill-new text)
    (emacsvox-icon 'mark-object)
    (message "Copied %d characters" (length text))))

(defun emacsvox-eterm-copy-region-to-register (register)
  "Copy visible text between the Term mark and live pointer to REGISTER."
  (interactive (list (register-read-with-preview "Copy to register: ")))
  (let ((text (emacsvox-eterm--marked-text)))
    (set-register register text)
    (emacsvox-icon 'mark-object)
    (message "Copied %d characters to register %c" (length text) register)))

(defun emacsvox-eterm-paste-register (register)
  "Send the text in REGISTER to the terminal program.
A newline in the register can submit a command."
  (interactive (list (register-read-with-preview "Paste from register: ")))
  (let ((contents (get-register register)))
    (cond
     ((stringp contents)
      (term-send-raw-string contents)
      (emacsvox-icon 'yank-object))
     (t (error "Register %c does not contain text"
               register)))))

(provide 'emacsvox-eterm-review)
;;; emacsvox-eterm-review.el ends here
