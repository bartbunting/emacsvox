;;; emacsvox-eterm.el --- Speech enable eterm -*- lexical-binding: t; -*-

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
;; Emacs Term uses the shared terminal reader for application output.
;; The C-t prefix controls the live review pointer and Term commands.

;;; Code:

;;; Forward variable declarations:

(defvar buffer-read-only)
(defvar emacsvox-eterm-keymap)
(defvar emacsvox-eterm-marker)
(defvar emacsvox-eterm-pointer)
(defvar emacsvox-eterm-prefix)
(defvar emacsvox-eterm-raw-prefix)
(defvar emacsvox-eterm-review-p)
(defvar emacsvox-prefix)
(defvar eterm-char-mode)
(defvar term-home-marker)
(defvar term-mode-map)
(defvar term-raw-escape-map)
(defvar term-raw-map)
;;;  required packages:
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'term)
(defvaralias 'emacsvox-eterm-maximum-windows 'emacsvox-terminal--region-count)
(defvaralias 'emacsvox-eterm-window-table 'emacsvox-terminal--region-table)
(defvaralias 'emacsvox-eterm-focus-window 'emacsvox-terminal--focus-region)
(defvaralias 'emacsvox-eterm-filter-window 'emacsvox-terminal--filter-region)
(require 'emacsvox-eterm-input)

;;;  custom

(defgroup emacsvox-eterm nil
  "Terminal emulator for the Emacsvox Desktop."
  :group 'emacsvox
  :prefix "emacsvox-eterm-")

;;;   keybindings:

(defvar emacsvox-eterm-keymap (make-keymap)
  "Keymap used to navigate a terminal without moving the cursor.")
(defvar emacsvox-eterm-prefix "\C-t"
  "Prefix char used by emacsvox for navigating an eterm.")

(defun emacsvox-eterm-setup-keys()
  "Make eterm usable with emacsvox"
  (define-prefix-command 'emacsvox-eterm-prefix-command
                         'emacsvox-eterm-keymap)
  (define-key term-mode-map emacsvox-eterm-prefix
              'emacsvox-eterm-prefix-command)
  (suppress-keymap emacsvox-eterm-keymap)
  (let  ((i 0))
    (while (< i 10)
      (define-key emacsvox-eterm-keymap
                  (format "%s" i) 'emacsvox-eterm-speak-predefined-window)
      (cl-incf i)))
  (define-key emacsvox-eterm-keymap "\C-i" 'emacsvox-eterm-speak-cursor)
  (define-key emacsvox-eterm-keymap "\C-q" 'emacsvox-toggle-eterm-autospeak)
  (define-key emacsvox-eterm-keymap " "  'emacsvox-eterm-speak-screen)
  (define-key emacsvox-eterm-keymap '[up] 'emacsvox-eterm-pointer-up)
  (define-key emacsvox-eterm-keymap '[down] 'emacsvox-eterm-pointer-down)
  (define-key emacsvox-eterm-keymap '[left] 'emacsvox-eterm-pointer-left)
  (define-key emacsvox-eterm-keymap '[right] 'emacsvox-eterm-pointer-right)
  (define-key emacsvox-eterm-keymap "a" 'emacsvox-eterm-pointer-to-left-edge)
  (define-key emacsvox-eterm-keymap "e" 'emacsvox-eterm-pointer-to-right-edge)
  (define-key
   emacsvox-eterm-keymap "\M-b" 'emacsvox-eterm-pointer-backward-word)
  (define-key
   emacsvox-eterm-keymap "\M-f"  'emacsvox-eterm-pointer-forward-word)
  (define-key emacsvox-eterm-keymap "." 'emacsvox-eterm-pointer-to-cursor)
  (define-key emacsvox-eterm-keymap "," 'emacsvox-eterm-speak-pointer)
  (define-key emacsvox-eterm-keymap "c" 'emacsvox-eterm-speak-pointer-char)
  (define-key emacsvox-eterm-keymap "w" 'emacsvox-eterm-speak-pointer-word)
  (define-key emacsvox-eterm-keymap "l" 'emacsvox-eterm-speak-pointer-line)
  (define-key emacsvox-eterm-keymap "p"  'emacsvox-eterm-pointer-up)
  (define-key emacsvox-eterm-keymap "n" 'emacsvox-eterm-pointer-down)
  (define-key emacsvox-eterm-keymap "b"  'emacsvox-eterm-pointer-left)
  (define-key emacsvox-eterm-keymap "f" 'emacsvox-eterm-pointer-right)
  (define-key emacsvox-eterm-keymap "h"
              'emacsvox-eterm-pointer-to-next-color-change)
  (define-key emacsvox-eterm-keymap "H"
              'emacsvox-eterm-pointer-to-previous-color-change)
  (define-key emacsvox-eterm-keymap "t" 'emacsvox-eterm-pointer-to-top)
  (define-key emacsvox-eterm-keymap "<" 'emacsvox-eterm-pointer-to-top)
  (define-key emacsvox-eterm-keymap ">" 'emacsvox-eterm-pointer-to-bottom)
  (define-key emacsvox-eterm-keymap "g" 'emacsvox-eterm-goto-line)
  (define-key emacsvox-eterm-keymap "s" 'emacsvox-eterm-search-forward)
  (define-key emacsvox-eterm-keymap "y"
              'emacsvox-eterm-kill-ring-save-region)
  (define-key emacsvox-eterm-keymap "x"
              'emacsvox-eterm-copy-region-to-register)
  (define-key emacsvox-eterm-keymap "v" 'emacsvox-eterm-paste-register)
  (define-key emacsvox-eterm-keymap "m" 'emacsvox-eterm-set-marker)
  (define-key emacsvox-eterm-keymap "\C-p"
              'emacsvox-eterm-toggle-pointer-mode)
  (define-key emacsvox-eterm-keymap "\C-w" 'emacsvox-eterm-define-window)
  (define-key emacsvox-eterm-keymap "\C-y"
              'emacsvox-eterm-yank-window)
  (define-key emacsvox-eterm-keymap "f"
              'emacsvox-eterm-set-filter-window)
  (define-key emacsvox-eterm-keymap "\C-f"
              'emacsvox-eterm-set-focus-window)
  (define-key emacsvox-eterm-keymap "A" 'emacsvox-eterm-toggle-filter-window)
  (define-key
   emacsvox-eterm-keymap "\C-a" 'emacsvox-eterm-toggle-focus-window)
  (define-key emacsvox-eterm-keymap "\C-d" 'emacsvox-eterm-describe-window)
  (define-key emacsvox-eterm-keymap "\C-m" 'emacsvox-eterm-speak-window)
  (define-key emacsvox-eterm-keymap "r" 'emacsvox-eterm-toggle-review)
  (define-key emacsvox-eterm-keymap "q" 'emacsvox-eterm-toggle-review)
  (and term-raw-escape-map
       (mapc
        #'(lambda (key)
            (define-key term-raw-escape-map key
                        (lookup-key (current-global-map) key)))
        '("\M-x" "\C-h")))
  t)

(defvar emacsvox-eterm-raw-prefix
  "\C-r"
  "Prefix key to use  to send out raw term input.
Useful when eterm is in review mode.")

(defun emacsvox-eterm-setup-raw-keys ()
  "Keep Term's raw input shortcuts local to its character map."
  (when term-raw-map
    ;; A mode change restores end-of-line on the global speech prefix.
    ;; Inherit that map so the repeated key can still reach the child.
    (let ((map (make-sparse-keymap)))
      (set-keymap-parent map emacsvox-keymap)
      (define-key term-raw-map emacsvox-prefix map))
    (emacsvox-keymap--bind-recovery
     term-raw-map 'emacsvox-eterm-maybe-send-raw t)
    (define-key term-raw-map emacsvox-eterm-prefix
                'emacsvox-eterm-prefix-command)
    (define-key term-raw-map emacsvox-eterm-raw-prefix term-raw-map)
    (define-key term-raw-map
                (concat emacsvox-eterm-raw-prefix emacsvox-eterm-raw-prefix)
                'emacsvox-eterm-maybe-send-raw)
    (define-key
     term-raw-map
     (concat emacsvox-eterm-prefix emacsvox-eterm-prefix)
     'emacsvox-eterm-maybe-send-raw)
    (define-key emacsvox-eterm-keymap emacsvox-eterm-raw-prefix
                term-raw-map)))

;;;   voice definitions  for eterm  highlight, underline etc

(defvar emacsvox-eterm-highlight-personality 'voice-bolden
  "Personality to show terminal highlighting.")

(defvar emacsvox-eterm-bold-personality 'voice-bolden
  "Personality to indicate terminal bold.")

(defvar emacsvox-eterm-underline-personality 'ursula
  "Personality to indicate terminal underlining.")

(defvar emacsvox-eterm-default-personality 'paul
  "Default personality for terminal.")

;;;   functions

;; nuke term cache info
(defun emacsvox-eterm-nuke-cached-info ()
  
  (setq term-current-row nil
        term-current-column nil))

;; Send the last input character as a  raw key,
;; ie without any interpretation.
;; Ensure you're in a terminal before sending it through."
(defun emacsvox-eterm-maybe-send-raw ()
  "Send a raw character through if in the terminal buffer.
Execute end of line if
in a non eterm buffer if executed via C-e C-e"
  (interactive)
  
  (cond
   ((or (eq major-mode 'term-mode)
        (eq major-mode 'tshell-mode))
    (term-send-raw))
   ((= last-input-event 5) (call-interactively #'move-end-of-line))
   (t (beep))))

(defun emacsvox-eterm-speak-cursor ()
  "Speak the position of the program cursor."
  (interactive)
  (let ((cell (emacsvox-eterm-position-to-coordinates
               (or (emacsvox-eterm--cursor) (point)))))
    (message "Cursor at row %d column %d" (cdr cell) (car cell))))

(defun emacsvox-eterm-speak-pointer ()
  "Speak current pointer position."
  (interactive)
  
  (let ((coordinates (emacsvox-eterm-position-to-coordinates
                      (marker-position emacsvox-eterm-pointer))))
    (message
     "Pointer at row %s column %s "
     (cdr coordinates) (car coordinates))))

(defun emacsvox-eterm-speak-screen (&optional flag)
  "Speak the screen.  Default is to speak from the emacsvox pointer  to point.
Optional prefix arg FLAG causes region above
the Emacsvox pointer to be spoken."
  (interactive "P")
  
  (if flag
      (emacsvox-speak-region term-home-marker  emacsvox-eterm-pointer)
    (emacsvox-speak-region  emacsvox-eterm-pointer (point-max))))

;;;   Speaking the screen pointer:

;; The pointer is an invisible marker that is
;; moved around to speak the screen.
;; The pointer is emacsvox-eterm-pointer and starts off at the cursor.
;; Speaking relative to the pointer:

(defun emacsvox-eterm-speak-pointer-line ()
  "Speak the line the pointer is on."
  (interactive)
  
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (emacsvox-speak-line)))

(defun emacsvox-eterm-speak-pointer-word ()
  "Speak the word  the pointer is on."
  (interactive)
  
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (emacsvox-speak-word nil)))

(defun emacsvox-eterm-speak-pointer-char (&optional prefix)
  "Speak char under eterm pointer.
Pronounces character phonetically unless  called with a PREFIX arg."
  (interactive "P")
  
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (emacsvox-speak-char prefix)))

;;;   moving the screen pointer:

(defun emacsvox-eterm-pointer-to-cursor ()
  "Move the pointer to the cursor."
  (interactive)
  (set-marker emacsvox-eterm-pointer (or (emacsvox-eterm--cursor) (point)))
  (when (called-interactively-p 'interactive)
    (emacsvox-icon 'large-movement)
    (emacsvox-eterm-speak-cursor)))

(defun emacsvox-eterm-pointer-to-top ()
  "Move the pointer to the top of the screen."
  (interactive)
  
  (save-excursion
    (goto-char term-home-marker)
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (emacsvox-icon 'large-movement)
      (emacsvox-speak-line))))

(defun emacsvox-eterm-pointer-to-bottom  ()
  "Move the pointer to the bottom  of the screen."
  (interactive)
  
  (save-excursion
    (goto-char (point-max))
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (emacsvox-icon 'large-movement)
      (emacsvox-speak-line))))

(defun emacsvox-eterm-pointer-up (count)
  "Move the pointer up a line.
Argument COUNT .specifies number of lines by which to move."
  (interactive "P")
  (setq count (or count 1))
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (forward-line (- count))
    (beginning-of-line)
    (cond
     ((<= (marker-position term-home-marker) (point))
      (set-marker emacsvox-eterm-pointer (point))
      (emacsvox-speak-line))
     (t (error "At top of screen. ")))))

(defun emacsvox-eterm-pointer-down (count)
  "Move the pointer down a line.
Argument COUNT specifies number of lines by which to move."
  (interactive "P")
  
  (setq count (or count 1))
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (forward-line count)
    (beginning-of-line)
    (cond
     ((<= (point) (point-max))
      (set-marker emacsvox-eterm-pointer (point))
      (emacsvox-speak-line))
     (t (error "Not that many lines on the screen")))))

(defun emacsvox-eterm-pointer-left (count)
  "Move the pointer left.
Argument COUNT specifies number of columns by which to move."
  (interactive "P")
  
  (setq count (or count 1))
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (backward-char count)
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (tts-stop)
      (emacsvox-speak-char t))))

(defun emacsvox-eterm-pointer-right (count)
  "Move the pointer right.
Argument COUNT specifies number of columns by which to move."
  (interactive "P")
  
  (setq count (or count 1))
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (forward-char  count)
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (tts-stop)
      (emacsvox-speak-char t))))

(defun emacsvox-eterm-pointer-to-right-edge ()
  "Move the pointer to the right edge."
  (interactive)
  
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (end-of-line)
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (tts-stop)
      (emacsvox-icon 'right)
      (emacsvox-speak-char t))))

(defun emacsvox-eterm-pointer-to-left-edge ()
  "Move the pointer to the right edge."
  (interactive)
  
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (forward-line 0)
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (tts-stop)
      (emacsvox-icon 'left)
      (emacsvox-speak-char t))))

(defun emacsvox-eterm-pointer-backward-word (count)
  "Move the pointer backward  by words.
Interactive numeric prefix arg specifies number of words to move.
Argument COUNT specifies number of words by which to move."
  (interactive "P")
  
  (setq count (or count 1))
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (condition-case nil
        (forward-word  (- count))
      (error nil))
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (emacsvox-speak-word))))

(defun emacsvox-eterm-pointer-forward-word (count)
  "Move the pointer forward by words.
Interactive numeric prefix arg specifies number of words to move.
Argument COUNT specifies number of words by which to move."
  (interactive "P")
  
  (setq count (or count 1))
  (save-excursion
    (goto-char emacsvox-eterm-pointer)
    (condition-case nil
        (forward-word  count)
      (error nil))
    (skip-syntax-forward " ")
    (set-marker emacsvox-eterm-pointer (point))
    (when (called-interactively-p 'interactive)
      (emacsvox-speak-word))))

(defun emacsvox-eterm-goto-line (line)
  "Move emacsvox eterm pointer to a specified LINE."
  (interactive "nGo to line:")
  (save-excursion
    (goto-char term-home-marker)
    (forward-line line)
    (set-marker emacsvox-eterm-pointer (point))
    (emacsvox-icon 'large-movement)
    (emacsvox-speak-line)))

(defun emacsvox-eterm-search-forward ()
  "Search forward on the terminal."
  (interactive)
  (emacsvox-eterm-search 1))

(defun emacsvox-eterm-search-backward ()
  "Search backward on the terminal."
  (interactive)
  (emacsvox-eterm-search -1))

;; Helper function for searching:

(defun emacsvox-eterm-search(direction)
  "Prompt for a string,
and try and locate it on the terminal.
If found, the Emacsvox pointer is left at the hit. "
  (let ((found nil)
        (start nil)
        (end nil)
        (string (read-from-minibuffer "Enter search string: ")))
    (if (= 1 direction)                 ; forward search
        (setq start  (marker-position emacsvox-eterm-pointer)
              end (point-max))
                                        ; backward search
      (setq start (marker-position emacsvox-eterm-pointer)
            end (marker-position term-home-marker)))
    (save-excursion
      (goto-char start)
      (save-restriction
        (narrow-to-region start end)
        (save-match-data
          (if (= 1 direction)           ;forward search
              (setq found (search-forward  string  end t))
            (setq found (search-backward   string end t))))
        (cond
         (found (set-marker emacsvox-eterm-pointer (point-marker))
                (emacsvox-icon 'search-hit)
                (emacsvox-eterm-speak-pointer-line))
         (t(emacsvox-icon 'search-miss)
           (message "%s not found " string)))))))

;;;   Highlight tracking:

;; Moving pointer  to the next highlighted portion of the screen:

(defun emacsvox-eterm-pointer-to-next-color-change  (&optional count)
  "Move the eterm pointer to the next color change.
This allows you to move between highlighted regions of the screen.
Optional argument COUNT specifies how many changes to skip."
  (interactive "p")
  
  (setq count (or count 1))
  (let ((current (tts-get-style emacsvox-eterm-pointer))
        (found nil))
    (save-excursion
      (goto-char emacsvox-eterm-pointer)
      (setq found (text-property-not-all (point) (point-max)
                                         'personality current))
      (cond
       (found (set-marker emacsvox-eterm-pointer found)
              (emacsvox-icon 'large-movement)
              (emacsvox-eterm-speak-pointer-line))
       (t (message "No color change found on the screen "))))))

(defun emacsvox-eterm-pointer-to-previous-color-change  (&optional count)
  "Move the eterm pointer to the next color change.
This allows you to move between highlighted regions of the screen.
Optional argument COUNT specifies how many changes to skip."
  (interactive "p")
  
  (setq count (or count 1))
  (let ((current (tts-get-style emacsvox-eterm-pointer))
        (found nil))
    (save-excursion
      (goto-char emacsvox-eterm-pointer)
      (setq found (text-property-not-all (point)  term-home-marker
                                         'personality current))
      (cond
       (found (set-marker emacsvox-eterm-pointer found)
              (emacsvox-icon 'large-movement)
              (emacsvox-eterm-speak-pointer-line))
       (t (message "No color change found on the screen "))))))

;;;   reviewing the terminal:
(defvar-local emacsvox-eterm-pointer nil
  "Terminal pointer. Can be moved around to listen to the contents of the
terminal. See commands provided by the emacsvox extension to eterm:
\\{emacsvox-eterm-keymap}
Each term-mode buffer has a buffer local value of this variable. ")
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

;;;   Cut and paste while reviewing:

(defvar-local emacsvox-eterm-marker nil
  "Marker used by emacsvox to yank when in eterm review mode.")

(defun emacsvox-eterm-set-marker ()
  "Set Emacsvox eterm marker.
This sets  the emacsvox eterm marker to the position pointed
to by the emacsvox eterm pointer."
  (interactive)
  (let ((coordinates nil))
    (set-marker emacsvox-eterm-marker
                (marker-position emacsvox-eterm-pointer))
    (setq coordinates
          (emacsvox-eterm-position-to-coordinates
           (marker-position emacsvox-eterm-pointer)))
    (when (called-interactively-p 'interactive)
      (emacsvox-icon 'mark-object)
      (tts-stop)
      (message "Set eterm mark at row %s column %s"
               (cdr coordinates)
               (car coordinates)))))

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
  "Paste contents of REGISTER at current location.
If the specified register contains text, then that text is
sent to the terminal as if it were typed by the user."
  (interactive (list (register-read-with-preview "Copy to register: ")))
  (let ((contents (get-register register)))
    (cond
     ((stringp contents)
      (term-send-raw-string contents)
      (emacsvox-icon 'yank-object))
     (t (error "Register %c does not contain text"
               register)))))

;;;   Numbered terminal regions:

;; Term's public window names use zero-based (column . row) pairs.
;; The shared commands prompt for one-based row and column numbers.

(defun emacsvox-eterm-make-window (top-left bottom-right right-stretch left-stretch)
  (emacsvox-terminal--rectangle top-left bottom-right right-stretch left-stretch))

(defun emacsvox-eterm-window-top-left (w) (aref w 0))
(defun emacsvox-eterm-window-bottom-right (w) (aref w 1))
(defun emacsvox-eterm-window-right-stretch (w) (aref w 2))
(defun emacsvox-eterm-window-left-stretch (w) (aref w 3))

(defun emacsvox-eterm-coordinate-within-window-p (coordinate id)
  "Whether COORDINATE is inside region ID, including stretched edges."
  (when (and coordinate id)
    (let* ((window (emacsvox-eterm-get-window id))
           (first (emacsvox-eterm-window-top-left window))
           (last (emacsvox-eterm-window-bottom-right window)))
      (and (<= (cdr first) (cdr coordinate) (cdr last))
           (or (emacsvox-eterm-window-left-stretch window)
               (<= (car first) (car coordinate)))
           (or (emacsvox-eterm-window-right-stretch window)
               (<= (car coordinate) (car last)))))))

(defun emacsvox-eterm-coordinates-to-position (coordinates)
  "Return the position of COORDINATES without inserting screen padding."
  (save-excursion
    (goto-char term-home-marker)
    (forward-line (cdr coordinates))
    (move-to-column (car coordinates))
    (point)))

(defun emacsvox-eterm-position-to-coordinates (pos)
  "Translate buffer position POS to a zero-based (column . row) pair."
  (let ((coordinates (emacsvox-terminal--cursor-coordinates
                      pos term-home-marker (point-max))))
    (unless coordinates (user-error "Choose a position on the live screen"))
    (cons (cdr coordinates) (car coordinates))))

(defun emacsvox-eterm-return-window-contents (eterm-window)
  "Return visible text in ETERM-WINDOW from the retained terminal display."
  (string-join (emacsvox-terminal--region-rows
                eterm-window (emacsvox-terminal--region-display)) "\n"))

(defun emacsvox-eterm-record-window
    (window-id top-left bottom-right &optional right-stretch left-stretch)
  "Record WINDOW-ID between TOP-LEFT and BOTTOM-RIGHT.
Extend to the edges named by RIGHT-STRETCH and LEFT-STRETCH."
  (emacsvox-terminal--record-region
   window-id top-left bottom-right right-stretch left-stretch))

(defun emacsvox-eterm-get-window (id)
  "Return the definition of terminal region ID."
  (emacsvox-terminal--region id))

(defun emacsvox-eterm-define-window (id)
  "Define region ID between the Term review mark and live pointer."
  (interactive "nDefine region number: ")
  (let ((first (emacsvox-eterm-position-to-coordinates emacsvox-eterm-marker))
        (last (emacsvox-eterm-position-to-coordinates emacsvox-eterm-pointer)))
    (emacsvox-terminal-define-region
     id (1+ (cdr first)) (1+ (car first)) (1+ (cdr last)) (1+ (car last))
     (y-or-n-p "Extend to the right edge? ") (y-or-n-p "Extend to the left edge? "))))

(defun emacsvox-eterm-speak-window (id)
  "Read terminal region ID."
  (interactive "nRead region number: ")
  (emacsvox-terminal-speak-region id))

(defun emacsvox-eterm-yank-window (id)
  "Insert the visible text of terminal region ID at point."
  (interactive "nInsert region number: ")
  (insert (emacsvox-eterm-return-window-contents (emacsvox-eterm-get-window id)))
  (emacsvox-icon 'yank-object)
  (message "Inserted region %d" id))

(defun emacsvox-eterm-describe-window (id)
  "Describe the bounds and monitoring settings of terminal region ID."
  (interactive "nDescribe region number: ")
  (emacsvox-terminal-describe-region id))

(defun emacsvox-eterm-set-focus-window (flag)
  "Choose a region to read.  A prefix argument FLAG clears the focus."
  (interactive "P")
  (emacsvox-terminal-set-focus-region
   (if flag 0 (read-number "Focus region, 0 for none: "))))

(defun emacsvox-eterm-set-filter-window (flag)
  "Choose a region to watch.  A prefix argument FLAG clears the filter."
  (interactive "P")
  (emacsvox-terminal-set-filter-region
   (if flag 0 (read-number "Filter region, 0 for none: "))))

(defun emacsvox-eterm-toggle-focus-window ()
  "Clear the focus or focus on region 1."
  (interactive)
  (emacsvox-terminal-set-focus-region (if emacsvox-eterm-focus-window 0 1)))

(defun emacsvox-eterm-toggle-filter-window ()
  "Clear the filter or watch region 1."
  (interactive)
  (emacsvox-terminal-set-filter-region (if emacsvox-eterm-filter-window 0 1)))

(defun emacsvox-eterm-speak-predefined-window ()
  "Read the terminal region selected with a digit from 0 to 9."
  (interactive)
  (emacsvox-eterm-speak-window (- last-input-event ?0)))

;;;   advice emulator

(defvar eterm-current-personality nil
  "Current personality for eterm. ")

(defun emacsvox--advice-term-before (&rest _)
  "Single window please!" (delete-other-windows))

(advice-add
 'term :before #'emacsvox--advice-term-before
 '((name . emacsvox)))

(defun emacsvox--advice-ansi-term-before (&rest _)
  "Single window please!" (delete-other-windows))

(advice-add
 'ansi-term :before #'emacsvox--advice-ansi-term-before
 '((name . emacsvox)))

(defun emacsvox--advice-term-mode-around (original &rest arguments)
  "Set up Term review and speech around ORIGINAL with ARGUMENTS.
The command `ansi-term' starts the child between two calls to
`term-mode'.  Save display requests before the second call resets
buffer-local variables."
  (let ((controls (emacsvox-eterm--display-controls)))
    (prog1 (apply original arguments)
      (emacsvox-eterm-setup-keys)
      (emacsvox-eterm-setup-raw-keys)
      (modify-syntax-entry 10 ">")
      (setq-local eterm-current-personality emacsvox-eterm-default-personality
                  emacsvox-eterm-pointer (copy-marker (point))
                  emacsvox-eterm-marker (copy-marker (point))
                  eterm-char-mode (term-in-char-mode)
                  eterm-line-mode (term-in-line-mode))
      (emacsvox-eterm--setup controls))))

(advice-add
 'term-mode :around #'emacsvox--advice-term-mode-around
 '((name . emacsvox)))

(defvar emacsvox-eterm-row nil
  "Record the eterm row last spoken")

(defvar emacsvox-eterm-column nil
  "Record the column last spoken")

(defvar-local emacsvox-eterm-autospeak t
  "Allow automatic speech in new Term buffers.
Use \\[emacsvox-toggle-eterm-autospeak] to change a running session.")

(defun emacsvox-toggle-eterm-autospeak (&optional prefix)
  "Toggle automatic feedback in this Term buffer.
With PREFIX, also use the new value for future Term buffers."
  (interactive "P")
  (let ((enabled (emacsvox-eat-toggle-autospeak)))
    (when prefix (setq-default emacsvox-eterm-autospeak enabled))
    enabled))

(defvar-local eterm-line-mode nil
  "T if eterm is in line mode.")

(defvar-local eterm-char-mode t
  "Flag indicating if eterm is in char mode.")

(defvar-local emacsvox-eterm-pointer-mode t
  "If T then the emacsvox pointer will not track the terminal cursor.
Do not set this by hand.
Use emacsvox-eterm-toggle-pointer-mode bound to
\\[emacsvox-eterm-toggle-pointer-mode].")

(defun emacsvox-eterm-activity-window (window)
  "T if terminal activity within bounds of window."
  (emacsvox-eterm-coordinate-within-window-p
   (cons (term-current-column) (term-current-row))
   window))

(ems-generate-switcher 'emacsvox-eterm-toggle-pointer-mode
                       'emacsvox-eterm-pointer-mode
                       "Toggle emacsvox eterm pointer mode.
With optional interactive prefix  arg, turn it on.
When emacsvox eterm is in pointer mode, the eterm read pointer
stays where it is rather than automatically moving to the terminal cursor when
there is terminal activity.")

(defun emacsvox--advice-term-dynamic-complete-around
    (original &rest arguments)
  "Speak text inserted by ORIGINAL completion."
  (let ((saved-point (point)))
    (let ((result (apply original arguments)))
      (unless (= saved-point (point))
        (emacsvox-speak-region saved-point (point)))
      result)))

(advice-add
 'term-dynamic-complete :around
 #'emacsvox--advice-term-dynamic-complete-around
 '((name . emacsvox)))

(voice-setup-add-map
 '(
   (term-underline voice-brighten-medium)
   ))

(defun emacsvox--advice-term-line-mode-after (&rest _)
  "Leave live review and confirm an explicit switch to line mode."
  (emacsvox-eterm--leave-review)
  (setq mode-line-process '("line"))
  (setq eterm-char-mode nil eterm-line-mode t)
  (when (ems-interactive-p 'term-line-mode)
    (emacsvox-terminal--present-mode 'line)))

(advice-add
 'term-line-mode :after #'emacsvox--advice-term-line-mode-after
 '((name . emacsvox)))

(defun emacsvox--advice-term-char-mode-after (&rest _)
  "Leave live review and confirm an explicit switch to character mode."
  (emacsvox-eterm--leave-review)
  (setq mode-line-process '("char"))
  (setq eterm-char-mode t eterm-line-mode nil)
  (emacsvox-eterm-setup-raw-keys)
  (when (ems-interactive-p 'term-char-mode)
    (emacsvox-terminal--present-mode 'char)))

(advice-add
 'term-char-mode :after #'emacsvox--advice-term-char-mode-after
 '((name . emacsvox)))

;;;   Advice term functions 

(cl-loop
 for target in
 '(term-next-input
   term-next-matching-input
   term-previous-input
   term-previous-matching-input)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak after interactive Term input-history movement."
       (when (ems-interactive-p ',target)
         (emacsvox-speak-line)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(cl-loop
 for target in '(term-previous-prompt term-next-prompt)
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Cue and speak after interactive Term prompt movement."
       (when (ems-interactive-p ',target)
         (emacsvox-icon 'item)
         (if (eolp)
             (emacsvox-speak-line)
           (emacsvox-speak-line 1))))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-term-dynamic-list-input-ring-after (&rest _)
  "speak"
  (message "Switch to the other window to browse the input history "))

(advice-add
 'term-dynamic-list-input-ring :after
 #'emacsvox--advice-term-dynamic-list-input-ring-after
 '((name . emacsvox)))

(defun emacsvox--advice-term-kill-output-after (&rest _)
  "speak"
  (when (ems-interactive-p 'term-kill-output)
    (emacsvox-icon 'delete-object)
    (message "Nuked output of last command ")))

(advice-add
 'term-kill-output :after #'emacsvox--advice-term-kill-output-after
 '((name . emacsvox)))

(cl-loop
 for (target message) in
 '((term-quit-subjob "Sent quit signal to subjob ")
   (term-stop-subjob "Stopped the subjob")
   (term-interrupt-subjob "Interrupted  the subjob"))
 for function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Announce an interactive signal sent to a Term subjob."
       (when (ems-interactive-p ',target)
         (message ,message)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

(defun emacsvox--advice-term-kill-input-before (&rest _)
  "Speak"
  (when (ems-interactive-p 'term-kill-input)
    (let
        ((pmark (process-mark (get-buffer-process (current-buffer)))))
      (when (> (point) (marker-position pmark))
        (emacsvox-icon 'delete-object)
        (emacsvox-speak-region pmark (point))))))

(advice-add
 'term-kill-input :before #'emacsvox--advice-term-kill-input-before
 '((name . emacsvox)))

(defun emacsvox--advice-term-dynamic-list-filename-completions-after
    (&rest _)
  "speak"
  (when (ems-interactive-p 'term-dynamic-list-filename-completions)
    (message
     "Switch to the completions window to browse the possible\ncompletions for filename at point")))

(advice-add
 'term-dynamic-list-filename-completions :after
 #'emacsvox--advice-term-dynamic-list-filename-completions-after
 '((name . emacsvox)))

(provide 'emacsvox-eterm)

;;; emacsvox-eterm.el ends here
