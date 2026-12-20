;;; emacsvox-ghostel-input.el --- Observe Ghostel input commands  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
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

;; Leave key encoding, line editing and protected input with Ghostel.
;; Pass terminal actions and explicit history navigation to shared readers.

;;; Code:

(require 'emacsvox-terminal)
(require 'emacsvox-ghostel-display)

(defvar ghostel--password-mode-p)
(defvar ghostel--password-prompt-active)
(defvar ghostel--password-handled-cursor)
(defvar ghostel--cursor-pos)
(defvar ghostel--input-mode)

(declare-function ghostel-alt-screen-p "ghostel" ())

(declare-function ghostel--line-mode-input-text "ghostel-line-mode" ())

(defvar-local emacsvox-ghostel--active nil
  "Whether the current Ghostel buffer owns the speech prefix.")
(defvar emacsvox-ghostel--bindings nil
  "Speech prefix ahead of Ghostel's character mode map.")

(defun emacsvox-ghostel--protected-p ()
  "Whether Ghostel is handling a password or still on its input row."
  (or (bound-and-true-p ghostel--password-mode-p)
      (bound-and-true-p ghostel--password-prompt-active)
      (and (bound-and-true-p ghostel--password-handled-cursor)
           (equal ghostel--cursor-pos ghostel--password-handled-cursor))))

(defun emacsvox-ghostel--anchor-row (cursor)
  "Track new output from the beginning of the input row at CURSOR."
  (emacsvox-terminal--anchor (save-excursion (goto-char cursor) (pos-bol))))

(defun emacsvox-ghostel--after-password ()
  "Restore the row boundary lost when the password minibuffer took focus."
  (when (and emacsvox-ghostel--active
             (eq emacsvox-terminal--output-skip-row-p 'protected)
             (not emacsvox-terminal--output-frontier)
             (emacsvox-ghostel--protected-p)
             (emacsvox-terminal--automatic-eligible-p))
    (emacsvox-ghostel--anchor-row (emacsvox-ghostel--cursor))))

(defun emacsvox-ghostel--before-input ()
  "Establish a fresh boundary for a key sent after a focus change."
  (emacsvox-terminal--check-origin)
  (when-let* (((not emacsvox-terminal--output-frontier))
              ((not (ghostel-alt-screen-p)))
              (cursor (emacsvox-ghostel--cursor)))
    (emacsvox-ghostel--anchor-row cursor)))

(defun emacsvox-ghostel--input (original &rest args)
  "Let ORIGINAL send ARGS once, associating its key with the rendered result."
  (if (or (not emacsvox-ghostel--active) (emacsvox-ghostel--protected-p)
          (not (memq ghostel--input-mode '(semi-char char))))
      (apply original args)
    (emacsvox-ghostel--before-input)
    (emacsvox-terminal--deliver-input 1 last-command-event
                                      (lambda () (apply original args)))))

(defun emacsvox-ghostel--line-send (original input)
  "Observe Return when ORIGINAL actually submits the editable INPUT."
  (if (or (not emacsvox-ghostel--active) (emacsvox-ghostel--protected-p))
      (funcall original input)
    (emacsvox-ghostel--before-input)
    (emacsvox-terminal--deliver-input 1 ?\r (lambda () (funcall original input)))))

(defun emacsvox-ghostel--history ()
  "Read the new line-mode input after an explicit history command."
  (when (and emacsvox-ghostel--active (eq ghostel--input-mode 'line)
             (emacsvox-terminal--foreground-p) (not (emacsvox-ghostel--protected-p)))
    (let ((text (string-trim-right (ghostel--line-mode-input-text))))
      (emacsvox-terminal--present-history
       (unless (string-empty-p text)
         (emacsvox-terminal--bounded-output (emacsvox-terminal--split-screen-rows text)))))))

(defun emacsvox-ghostel--prompt-navigation (&rest _)
  "Read the prompt reached by a Ghostel navigation command."
  (when (and emacsvox-ghostel--active (emacsvox-terminal--foreground-p)
             (memq this-command '(ghostel-previous-prompt ghostel-next-prompt)))
    (emacsvox-terminal--present-prompt-navigation)))

(defun emacsvox-ghostel--paste (original text)
  "Observe ORIGINAL pasting TEXT without retaining a clipboard copy."
  (if (or (not emacsvox-ghostel--active) (emacsvox-ghostel--protected-p)
          (not (stringp text)) (string-empty-p text))
      (funcall original text)
    (emacsvox-ghostel--before-input)
    (emacsvox-terminal--prepare-paste text)
    (prog1 (funcall original text)
      (when (and (emacsvox-terminal--foreground-p)
                 (memq this-command '(ghostel-paste ghostel-yank ghostel-yank-pop
                                      ghostel-xterm-paste ghostel-mouse-paste-primary-or-release)))
        (emacsvox-terminal--present-paste)))))

(defun emacsvox-ghostel--install-input ()
  "Install the speech prefix and observe input after Ghostel loads."
  (let ((map (make-sparse-keymap)))
    (define-key map emacsvox-prefix 'emacsvox-keymap)
    (setq emacsvox-ghostel--bindings (list (cons 'emacsvox-ghostel--active map))))
  (add-to-list 'emulation-mode-map-alists 'emacsvox-ghostel--bindings)

  (advice-add 'ghostel--prompt-password :after #'emacsvox-ghostel--after-password)
  (advice-add 'ghostel--paste-text :around #'emacsvox-ghostel--paste)
  (advice-add 'ghostel-line-mode-send-input :around #'emacsvox-ghostel--line-send)
  (dolist (command '(ghostel-line-mode-history-previous ghostel-line-mode-history-next))
    (advice-add command :after #'emacsvox-ghostel--history))
  (dolist (command '(ghostel-next-prompt ghostel-previous-prompt))
    (advice-add command :after #'emacsvox-ghostel--prompt-navigation))
  ;; C-c C-c and the other literal control commands bypass the encoder.
  (dolist (command '(ghostel--self-insert ghostel--send-event
                     ghostel-send-C-c ghostel-send-C-d ghostel-send-C-g
                     ghostel-send-C-z ghostel-send-C-backslash))
    (advice-add command :around #'emacsvox-ghostel--input)))

(provide 'emacsvox-ghostel-input)
;;; emacsvox-ghostel-input.el ends here
