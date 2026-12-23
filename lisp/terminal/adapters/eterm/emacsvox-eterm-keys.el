;;; emacsvox-eterm-keys.el --- Term review and raw input bindings  -*- lexical-binding: t; -*-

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

;; Both editing modes use the same live review prefix.  Keep repeated
;; keys that send raw input local to Term and leave the global speech
;; prefix available for review commands.

;;; Code:

(require 'term)
(require 'emacsvox-keymap)
(declare-function emacsvox-eterm--complete-line "emacsvox-eterm-input" ())
(declare-function emacsvox-eterm-speak-predefined-window "emacsvox-eterm-regions" ())

(defvar emacsvox-eterm-keymap (make-keymap)
  "Keymap for live review without moving the program cursor.")

(defvar emacsvox-eterm-prefix "\C-t"
  "Prefix for live review in Term.")

(defvar emacsvox-eterm-raw-prefix "\C-r"
  "Prefix for raw Term input during live review.")

(defconst emacsvox-eterm--review-bindings
  '(("\C-i" . emacsvox-eterm-speak-cursor)
    ("\C-q" . emacsvox-toggle-eterm-autospeak)
    (" " . emacsvox-eterm-speak-screen)
    ([up] . emacsvox-eterm-pointer-up)
    ([down] . emacsvox-eterm-pointer-down)
    ([left] . emacsvox-eterm-pointer-left)
    ([right] . emacsvox-eterm-pointer-right)
    ("a" . emacsvox-eterm-pointer-to-left-edge)
    ("e" . emacsvox-eterm-pointer-to-right-edge)
    ("\M-b" . emacsvox-eterm-pointer-backward-word)
    ("\M-f" . emacsvox-eterm-pointer-forward-word)
    ("." . emacsvox-eterm-pointer-to-cursor)
    ("," . emacsvox-eterm-speak-pointer)
    ("c" . emacsvox-eterm-speak-pointer-char)
    ("w" . emacsvox-eterm-speak-pointer-word)
    ("l" . emacsvox-eterm-speak-pointer-line)
    ("p" . emacsvox-eterm-pointer-up)
    ("n" . emacsvox-eterm-pointer-down)
    ("b" . emacsvox-eterm-pointer-left)
    ("h" . emacsvox-eterm-pointer-to-next-color-change)
    ("H" . emacsvox-eterm-pointer-to-previous-color-change)
    ("t" . emacsvox-eterm-pointer-to-top)
    ("<" . emacsvox-eterm-pointer-to-top)
    (">" . emacsvox-eterm-pointer-to-bottom)
    ("g" . emacsvox-eterm-goto-line)
    ("s" . emacsvox-eterm-search-forward)
    ("y" . emacsvox-eterm-kill-ring-save-region)
    ("x" . emacsvox-eterm-copy-region-to-register)
    ("v" . emacsvox-eterm-paste-register)
    ("m" . emacsvox-eterm-set-marker)
    ("\C-p" . emacsvox-eterm-toggle-pointer-mode)
    ("\C-w" . emacsvox-eterm-define-window)
    ("\C-y" . emacsvox-eterm-yank-window)
    ("f" . emacsvox-eterm-set-filter-window)
    ("\C-f" . emacsvox-eterm-set-focus-window)
    ("A" . emacsvox-eterm-toggle-filter-window)
    ("\C-a" . emacsvox-eterm-toggle-focus-window)
    ("\C-d" . emacsvox-eterm-describe-window)
    ("\C-m" . emacsvox-eterm-speak-window)
    ("r" . emacsvox-eterm-toggle-review)
    ("q" . emacsvox-eterm-toggle-review))
  "Commands under the live review prefix, apart from digits and raw input.")

(defun emacsvox-eterm--setup-review-map ()
  "Build the prefix shared by Term's line, character and review maps."
  (define-prefix-command 'emacsvox-eterm-prefix-command 'emacsvox-eterm-keymap)
  (suppress-keymap emacsvox-eterm-keymap)
  (dotimes (digit 10)
    (define-key emacsvox-eterm-keymap (number-to-string digit)
                #'emacsvox-eterm-speak-predefined-window))
  (dolist (binding emacsvox-eterm--review-bindings)
    (define-key emacsvox-eterm-keymap (car binding) (cdr binding))))

(defun emacsvox-eterm-setup-keys ()
  "Install Term review keys and offer completion on an uncustomized Tab."
  (emacsvox-eterm--setup-review-map)
  (define-key term-mode-map emacsvox-eterm-prefix 'emacsvox-eterm-prefix-command)
  (when (memq (lookup-key term-mode-map "\t") '(nil indent-for-tab-command))
    (define-key term-mode-map "\t" #'emacsvox-eterm--complete-line))
  (when term-raw-escape-map
    (dolist (key '("\M-x" "\C-h"))
      (define-key term-raw-escape-map key (lookup-key (current-global-map) key))))
  t)

(defun emacsvox-eterm-maybe-send-raw ()
  "Send the last key to Term, or recover end of line with C-e C-e elsewhere."
  (interactive)
  (cond
   ((memq major-mode '(term-mode tshell-mode)) (term-send-raw))
   ((= last-input-event 5) (call-interactively #'move-end-of-line))
   (t (beep))))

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

(provide 'emacsvox-eterm-keys)
;;; emacsvox-eterm-keys.el ends here
