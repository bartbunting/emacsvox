;;; emacsvox-eat-hooks.el --- Attach EAT hooks and embedded Eshell terminals  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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

;; Record EAT bells, shell marks and process events.  Retain responsibility
;; for an embedded terminal until Eshell publishes its next prompt.

;;; Code:

(require 'emacsvox-terminal)
(require 'emacsvox-eat-display)

(defvar eat-char-mode-map)
(defvar eat-blink-mode)
(defvar eat-eshell-char-mode-map)
(defvar eat-eshell-emacs-mode-map)
(defvar eat-eshell-exec-hook)
(defvar eat-eshell-exit-hook)
(defvar eat-eshell-mode)
(defvar eat-eshell-semi-char-mode-map)
(defvar eat-eshell-update-hook)
(defvar eat-eshell-visual-command-mode)
(defvar eat-line-mode-map)
(defvar eat--line-mode)
(defvar eat-mode-map)
(defvar eat-semi-char-mode-map)
(defvar eat-terminal)
(defvar emacsvox-eat--adapter)
(defvar eat-trace-mode)
(defvar eshell-parent-buffer)

(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-live-p "eat" (object))
(declare-function eat-term-parameter "eat" (terminal parameter))
(declare-function eat-term-set-parameter "eat" (terminal parameter value))

(defvar-local emacsvox-eat--eshell-output-owned-p nil
  "Non-nil until Eshell publishes the prompt after an EAT-owned command.")

(defun emacsvox-eat--install-prompt-observer ()
  "Wrap the terminal's public parsed-UI callback once when one exists."
  (when (and eat-terminal (eat-term-live-p eat-terminal))
    (let ((original (eat-term-parameter eat-terminal 'ui-command-function)))
      (when (and (functionp original)
                 (not (eq original #'emacsvox-eat--prompt-ui-command)))
        ;; The optional package can be absent when Emacsvox is compiled.
        ;; Call its public setter directly in both observer installers.
        (eat-term-set-parameter eat-terminal 'emacsvox-eat-original-ui-command original)
        (eat-term-set-parameter eat-terminal 'ui-command-function
                                #'emacsvox-eat--prompt-ui-command)))))

(defun emacsvox-eat--observe-bell (terminal)
  "Record and, when appropriate, announce a bell from TERMINAL.
The terminal's original bell callback has already run."
  (when-let* ((buffer
               (ignore-errors
                 (eat-term-parameter terminal 'emacsvox-eat-buffer)))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (eq terminal eat-terminal)
        (emacsvox-terminal--bell)))))

(defun emacsvox-eat--ring-bell (terminal)
  "Preserve TERMINAL's original bell callback, then notify Emacsvox safely."
  (let ((original
         (ignore-errors
           (eat-term-parameter
            terminal 'emacsvox-eat-original-ring-bell-function))))
    (prog1
        (when (and (functionp original)
                   (not (eq original #'emacsvox-eat--ring-bell)))
          (funcall original terminal))
      ;; Accessibility feedback must never break terminal escape processing.
      (condition-case nil
          (emacsvox-eat--observe-bell terminal)
        (error nil)))))

(defun emacsvox-eat--install-bell-observer ()
  "Wrap the current terminal's public bell callback exactly once."
  (emacsvox-eat--install-prompt-observer)
  (when (and eat-terminal (eat-term-live-p eat-terminal))
    (let ((current
           (eat-term-parameter eat-terminal 'ring-bell-function)))
      (unless (eq current #'emacsvox-eat--ring-bell)
        (eat-term-set-parameter
         eat-terminal 'emacsvox-eat-original-ring-bell-function current)
        (eat-term-set-parameter eat-terminal 'emacsvox-eat-buffer (current-buffer))
        (eat-term-set-parameter eat-terminal 'ring-bell-function
                                #'emacsvox-eat--ring-bell)))))

(defun emacsvox-eat--eshell-visual-command-p ()
  "Return non-nil in a normal EAT buffer launched for an Eshell visual command."
  (and (boundp 'eshell-parent-buffer)
       (buffer-live-p eshell-parent-buffer)))

(defun emacsvox-eat--seed-display ()
  "Observe the empty display EAT creates before the exec hook."
  (emacsvox-eat--install-bell-observer)
  (let ((views (emacsvox-terminal--layout-views (emacsvox-terminal--capture-screen))))
    (emacsvox-terminal--publish-views (plist-get views :active) (plist-get views :outer))))

(defun emacsvox-eat--process-started (process &optional quiet-start-p)
  "Attach EAT PROCESS, with QUIET-START-P for an embedded or existing child."
  (emacsvox-terminal--begin-process
   process #'emacsvox-eat--seed-display quiet-start-p
   (and (emacsvox-eat--eshell-visual-command-p) "Eshell visual command")))

(defun emacsvox-eat--process-exited (process)
  "Finish PROCESS after EAT drains its last queued output."
  (emacsvox-terminal--finish-process process))

(defun emacsvox-eat--eshell-process-started ()
  "Initialize observation for EAT's terminal embedded in Eshell."
  (emacsvox-eat--setup-buffer-state)
  (setq emacsvox-eat--eshell-output-owned-p t)
  (if-let* ((process (get-buffer-process (current-buffer))))
      (progn
        ;; Every external Eshell command is a new process, not a restart of
        ;; the Eshell session, so command start remains quiet.
        (emacsvox-eat--process-started process 'quiet))
    ;; EAT normally associates the process with the Eshell buffer before this
    ;; hook.  If that invariant changes, invalidate stale content and let the
    ;; first update establish a baseline without inventing process identity.
    (emacsvox-terminal--cancel-process)))

(defun emacsvox-eat--eshell-process-exited ()
  "Finish observation for EAT's terminal embedded in Eshell."
  (if emacsvox-terminal--active-process
      (emacsvox-eat--process-exited emacsvox-terminal--active-process)
    (emacsvox-terminal--cancel-process)))

(defun emacsvox-eat--eshell-prompt-ready ()
  "Release EAT's output ownership after Eshell publishes its next prompt."
  (when (local-variable-p 'emacsvox-eat--eshell-output-owned-p)
    (setq emacsvox-eat--eshell-output-owned-p nil)))

(defun emacsvox-eat--invalidate-all-buffer-state ()
  "Advance the generation of every initialized EAT speech buffer."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (boundp 'emacsvox-eat--adapter)
                   (emacsvox-terminal--attached-p emacsvox-eat--adapter)
                   (local-variable-p 'emacsvox-terminal--generation))
          (emacsvox-terminal--advance-generation))))))

(defun emacsvox--advice-eat-reset-before (&rest _)
  "Invalidate pending EAT speech state before resetting the terminal."
  (emacsvox-terminal--advance-generation))

(defun emacsvox--advice-eat-reload-before (&rest _)
  "Invalidate pending speech state in every EAT buffer before reload."
  (emacsvox-eat--invalidate-all-buffer-state))

;;;  Map Faces:

(voice-setup-add-map
 '(
   (eat-shell-prompt-annotation-failure voice-lighten)
   (eat-shell-prompt-annotation-running voice-monotone)
   (eat-shell-prompt-annotation-success voice-animate)
   (eat-term-bold voice-bolden)
   (eat-term-italic voice-smoothen)))

(defun emacsvox-eat--setup-buffer-state ()
  "Install session tracking and EAT's bell and prefix bindings."
  (emacsvox-terminal--setup emacsvox-eat--adapter)
  (emacsvox-eat--install-bell-observer)
  (cl-loop
   for map-symbol in
   '(eat-line-mode-map eat-semi-char-mode-map eat-mode-map eat-char-mode-map
     eat-eshell-emacs-mode-map eat-eshell-semi-char-mode-map
     eat-eshell-char-mode-map)
   for map = (and (boundp map-symbol) (symbol-value map-symbol))
   do
   (when (keymapp map) (define-key map emacsvox-prefix 'emacsvox-keymap))))

(defun emacsvox-eat-mode-setup ()
  "Placed on eat-mode-hook to do Emacsvox setup."
  (emacsvox-terminal--use-terminal-speech)
  (emacsvox-eat--setup-buffer-state))

(defun emacsvox-eat-update-hook ()
  "Speak an EAT update when its buffer is selected."
  ;; EAT restores the caller's narrowing before running this hook.  A
  ;; completion function may be looking only at the unsent draft.
  (save-restriction
    (widen)
    (emacsvox-eat--install-bell-observer)
    (emacsvox-terminal--update))
  (emacsvox-terminal--restore-draft-restriction))

(provide 'emacsvox-eat-hooks)
;;; emacsvox-eat-hooks.el ends here
