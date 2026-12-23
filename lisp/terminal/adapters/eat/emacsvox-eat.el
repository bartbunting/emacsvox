;;; emacsvox-eat.el --- Speech-enable EAT  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, eat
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

;; Load this adapter to attach Emacsvox to Eat and its Eshell sessions.
;; Display, render and input translate package state and commands into
;; the shared terminal interface.  Installation checks the local patch
;; record once when Eat loads.  See `emacsvox-terminal' for the common
;; coordinator and review commands.

;;; Code:

(require 'emacsvox-eat-hooks)
(require 'emacsvox-eat-display)
(require 'emacsvox-eat-input)
(require 'emacsvox-eat-installation)

;;; Install input, rendering and process handlers together on load and reload.

(defun emacsvox--advice-eat-after (&rest _)
  "Speak after opening Eat."
  (when (ems-interactive-p 'eat)
    (emacsvox-icon 'open-object) (emacsvox-speak-mode-line)))

(defconst emacsvox-eat--advice-targets
  (append emacsvox-eat--history-navigation-targets
          emacsvox-eat--history-isearch-targets
          emacsvox-eat--prompt-navigation-targets
          '(eat-reload eat-reset)
          emacsvox-eat--mode-targets
          '(eat))
  "Current Eat targets that receive native after advice.")

(defconst emacsvox-eat--before-advice
  '((eat-reset . emacsvox--advice-eat-reset-before)
    (eat-reload . emacsvox--advice-eat-reload-before))
  "EAT targets and native before-advice used for state invalidation.")

(defconst emacsvox-eat--around-advice
  (append
   '((eat-send-password . emacsvox--advice-eat-send-password-around)
     (eat-term-send-string-as-yank . emacsvox-eat--paste)
     (eat-line-delchar-or-eof . emacsvox-eat--line-delete)
     (eat-line-send-input . emacsvox--advice-eat-line-send-input-around)
     (eat-line-send . emacsvox-eat--line-send)
     (eat-term-process-output . emacsvox-eat--process-rendered-output)
     (eat-self-input . emacsvox--advice-eat-self-input-around))
   (mapcar
    (lambda (target)
      (cons target #'emacsvox-terminal--history-navigation-around))
    emacsvox-eat--history-navigation-targets))
  "EAT targets and native around-advice used for bounded input state.")

(defun emacsvox-eat--install-advice ()
  "Install native advice after the optional Eat package loads."
  (emacsvox-eat--install-editor-keys)
  (add-hook 'eat--line-mode-hook #'emacsvox-eat--finish-draft)
  ;; Earlier EAT versions ignore this event in line mode.
  (when (and (boundp 'eat-line-mode-map)
             (eq (lookup-key eat-line-mode-map [xterm-paste]) 'xterm-paste)
             (not (advice-member-p #'emacsvox--advice-eat-draft-paste-around 'xterm-paste)))
    (advice-add 'xterm-paste :around #'emacsvox--advice-eat-draft-paste-around
                '((name . emacsvox-state))))
  ;; Preparation now runs inside the guard for a failed line submission.
  (when (fboundp 'eat-line-send-input)
    (advice-remove 'eat-line-send-input #'emacsvox--advice-eat-line-send-input-before))
  ;; Reloads must remove the superseded fixed-label raw-input adapter before
  ;; installing observed deletion feedback.
  (when (fboundp 'eat-self-input)
    (advice-remove
     'eat-self-input 'emacsvox--advice-eat-self-input-after))
  ;; A reload must retire both the old command hooks and the separate
  ;; sender hooks.  One around advice now observes delivery in the target.
  (dolist (target (cons 'eat-term-send-string-as-yank (mapcar #'car emacsvox-eat--yank-labels)))
    (when (fboundp target)
      (advice-remove target 'emacsvox-eat--before-terminal-paste)
      (advice-remove target (intern (format "emacsvox--advice-%s-after" target)))))
  (dolist (target emacsvox-eat--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox))))))
  (dolist (entry emacsvox-eat--before-advice)
    (let ((target (car entry))
          (function (cdr entry)))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :before function '((name . emacsvox-state))))))
  (dolist (entry emacsvox-eat--around-advice)
    (let ((target (car entry))
          (function (cdr entry)))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :around function '((name . emacsvox-state))))))
  ;; The delivery guard now covers both preparation and sending.
  (when (fboundp 'eat-self-input)
    (advice-remove 'eat-self-input #'emacsvox--advice-eat-self-input-before)))

(defun emacsvox--advice-eat-reload-after (&rest _)
  "Speak after reloading Eat."
  (emacsvox-eat--install-advice)
  (when (ems-interactive-p 'eat-reload)
    (emacsvox-terminal--submit
     "Reloaded EAT"
     (emacsvox-terminal--facts 'command-interaction 'operation-completed)
     'state-change 'task-done)))

(defun emacsvox--advice-eat-reset-after (&rest _)
  "Speak after resetting Eat."
  (when (ems-interactive-p 'eat-reset)
    (emacsvox-terminal--submit
     "Reset EAT"
     (emacsvox-terminal--facts 'command-interaction 'operation-completed)
     'state-change 'task-done)))

(defun emacsvox-eat--attach-existing ()
  "Attach quietly to a buffer that was already open when speech loaded."
  (when (and (not (emacsvox-terminal--attached-p))
             (emacsvox-eat--owns-buffer-p))
    (if (derived-mode-p 'eshell-mode)
        (emacsvox-eat--eshell-process-started)
      (emacsvox-eat-mode-setup)
      (when (emacsvox-eat--live-p)
        (emacsvox-eat--process-started (get-buffer-process (current-buffer)) 'quiet)))))

(with-eval-after-load 'eat
  (emacsvox-eat--install-advice)
  (emacsvox-eat--check-installation)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (emacsvox-eat--attach-existing))))

(add-hook 'eat-mode-hook #'emacsvox-eat-mode-setup)
(add-hook 'eat-update-hook #'emacsvox-eat-update-hook)
(add-hook 'eat-exec-hook #'emacsvox-eat--process-started)
(add-hook 'eat-exit-hook #'emacsvox-eat--process-exited)
(add-hook 'eat-eshell-update-hook #'emacsvox-eat-update-hook)
(add-hook 'eat-eshell-exec-hook #'emacsvox-eat--eshell-process-started)
(add-hook 'eat-eshell-exit-hook #'emacsvox-eat--eshell-process-exited)
(add-hook 'eshell-after-prompt-hook #'emacsvox-eat--eshell-prompt-ready)

(provide 'emacsvox-eat)

;;; emacsvox-eat.el ends here
