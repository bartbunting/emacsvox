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
;; The C-t prefix invokes the live pointer commands in emacsvox-eterm-review.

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
(require 'emacsvox-eterm-review)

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
  (when (memq (lookup-key term-mode-map "\t") '(nil indent-for-tab-command))
    (define-key term-mode-map "\t" #'emacsvox-eterm--complete-line))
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
                  eterm-char-mode (term-in-char-mode)
                  eterm-line-mode (term-in-line-mode))
      (emacsvox-eterm--init-pointer)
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
  (let ((enabled (emacsvox-terminal-toggle-autospeak)))
    (when prefix (setq-default emacsvox-eterm-autospeak enabled))
    enabled))

(defvar-local eterm-line-mode nil
  "T if eterm is in line mode.")

(defvar-local eterm-char-mode t
  "Flag indicating if eterm is in char mode.")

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
  (emacsvox-terminal--finish-draft)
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
