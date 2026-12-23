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

;; Activate the built-in Term adapter.  Line and character modes share
;; the terminal reader and the live review pointer under C-t.

;;; Code:

(require 'emacsvox-preamble)
(require 'term)
(require 'emacsvox-eterm-regions)
(require 'emacsvox-eterm-hooks)
(require 'emacsvox-eterm-input)
(require 'emacsvox-eterm-keys)
(require 'emacsvox-eterm-review)
(require 'emacsvox-eterm-feedback)

(defgroup emacsvox-eterm nil
  "Terminal emulator for the Emacsvox Desktop."
  :group 'emacsvox
  :prefix "emacsvox-eterm-")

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
  "Whether this Term buffer uses line mode.")

(defvar-local eterm-char-mode t
  "Whether this Term buffer uses character mode.")

;;; Historical display settings and cached coordinates

(defvar emacsvox-eterm-highlight-personality 'voice-bolden
  "Personality to show terminal highlighting.")

(defvar emacsvox-eterm-bold-personality 'voice-bolden
  "Personality to indicate terminal bold.")

(defvar emacsvox-eterm-underline-personality 'ursula
  "Personality to indicate terminal underlining.")

(defvar emacsvox-eterm-default-personality 'paul
  "Default personality for terminal.")

(defvar eterm-current-personality nil
  "Current personality in this Term buffer.")

(defvar emacsvox-eterm-row nil
  "Last Term row spoken.")

(defvar emacsvox-eterm-column nil
  "Last Term column spoken.")

(defun emacsvox-eterm-nuke-cached-info ()
  "Invalidate the cached Term cursor coordinates."
  (setq term-current-row nil
        term-current-column nil))

;;; Startup and input mode changes

(defun emacsvox--advice-term-before (&rest _)
  "Start Term in one window."
  (delete-other-windows))

(defun emacsvox--advice-ansi-term-before (&rest _)
  "Start ANSI Term in one window."
  (delete-other-windows))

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

(defun emacsvox--advice-term-line-mode-after (&rest _)
  "Leave live review and confirm an explicit switch to line mode."
  (emacsvox-eterm--leave-review)
  (setq mode-line-process '("line"))
  (setq eterm-char-mode nil eterm-line-mode t)
  (when (ems-interactive-p 'term-line-mode)
    (emacsvox-terminal--present-mode 'line)))

(defun emacsvox--advice-term-char-mode-after (&rest _)
  "Leave live review and confirm an explicit switch to character mode."
  (emacsvox-terminal--finish-draft)
  (emacsvox-eterm--leave-review)
  (setq mode-line-process '("char"))
  (setq eterm-char-mode t eterm-line-mode nil)
  (emacsvox-eterm-setup-raw-keys)
  (when (ems-interactive-p 'term-char-mode)
    (emacsvox-terminal--present-mode 'char)))

(defun emacsvox-eterm--install ()
  "Enable Term startup, input, output and command feedback."
  (voice-setup-add-map '((term-underline voice-brighten-medium)))
  (emacsvox-eterm--install-hooks)
  (emacsvox-eterm--install-input)
  (emacsvox-eterm--install-feedback)
  (advice-add 'term :before #'emacsvox--advice-term-before '((name . emacsvox)))
  (advice-add 'ansi-term :before #'emacsvox--advice-ansi-term-before '((name . emacsvox)))
  (advice-add 'term-mode :around #'emacsvox--advice-term-mode-around '((name . emacsvox)))
  (advice-add 'term-line-mode :after #'emacsvox--advice-term-line-mode-after '((name . emacsvox)))
  (advice-add 'term-char-mode :after #'emacsvox--advice-term-char-mode-after '((name . emacsvox))))

(emacsvox-eterm--install)

(provide 'emacsvox-eterm)
;;; emacsvox-eterm.el ends here
