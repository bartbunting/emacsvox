;;; emacsvox-exwm.el --- Speech-enable EXWM  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop exwm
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
;;; EXWM ==  Emacs X Window Manager
;;; This module speech-enables and integrates EXWM on the Emacsvox
;;; Audio Desktop
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'exwm "exwm" 'no-error)

(defvar emacsvox--message-presenter)
(defvar exwm-workspace-index-map)
(defvar exwm--floating-frame)
(defvar exwm--input-mode)
(defvar exwm-mode-map)
(defvar exwm-workspace--current)
(defvar exwm-workspace--list)
(declare-function exwm-layout--iconic-state-p "ext:exwm-layout" (&optional id))
(declare-function exwm-layout--fullscreen-p "ext:exwm-layout" ())
(declare-function exwm-workspace--position "ext:exwm-workspace" (frame))
(declare-function exwm-workspace-switch "ext:exwm-workspace" (frame-or-index &optional force))

;;; Window state

(defvar emacsvox-exwm--active nil
  "Non-nil while the outer EXWM command handles its own feedback.")

(defconst emacsvox-exwm--window-commands
  '(exwm-floating-hide exwm-floating-toggle-floating
    exwm-input-grab-keyboard exwm-input-release-keyboard exwm-input-toggle-keyboard
    exwm-layout-set-fullscreen exwm-layout-unset-fullscreen exwm-layout-toggle-fullscreen
    exwm-layout-show-mode-line exwm-layout-hide-mode-line exwm-layout-toggle-mode-line))

(defun emacsvox-exwm--state (command)
  "Return the effective state that COMMAND can change in this buffer."
  (pcase command
    ((or 'exwm-layout-show-mode-line 'exwm-layout-hide-mode-line 'exwm-layout-toggle-mode-line)
     ;; EXWM can hide the mode line on one window without changing its buffer.
     (let ((window (if (frame-live-p exwm--floating-frame)
                       (frame-first-window exwm--floating-frame)
                     (selected-window))))
       (pcase (window-parameter window 'mode-line-format)
         ('none nil)
         ('nil (and mode-line-format t))
         (_ t))))
    ('exwm-floating-hide
     (and (derived-mode-p 'exwm-mode) exwm--floating-frame (exwm-layout--iconic-state-p)))
    ('exwm-floating-toggle-floating (and exwm--floating-frame t))
    ((or 'exwm-input-grab-keyboard 'exwm-input-release-keyboard 'exwm-input-toggle-keyboard)
     exwm--input-mode)
    (_ (and (exwm-layout--fullscreen-p) t))))

(defun emacsvox-exwm--report (text icon)
  "Announce TEXT and ICON together after an EXWM state change."
  (emacsvox-aural-submit
   text :module 'exwm
   :occasion (if (eq icon 'select-object) 'navigation 'state-change)
   :interruption-policy (if tts-stop-immediately 'lane 'none)
   :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))

(defun emacsvox-exwm--window-result (command state)
  "Announce the changed STATE left by COMMAND."
  (pcase command
    ('exwm-floating-hide
     (when state (emacsvox-exwm--report "Hid floating window" 'close-object)))
    ((or 'exwm-input-grab-keyboard 'exwm-input-release-keyboard 'exwm-input-toggle-keyboard)
     (pcase state
       ('line-mode (emacsvox-exwm--report "Line mode" 'off))
       ('char-mode (emacsvox-exwm--report "Char mode" 'on))))
    ('exwm-layout-set-fullscreen (emacsvox-exwm--report "Full screen" 'window-resize))
    ('exwm-layout-show-mode-line (emacsvox-exwm--report "Showing mode line" 'open-object))
    ('exwm-layout-hide-mode-line (emacsvox-exwm--report "Hid mode line" 'close-object))
    (_ (emacsvox-exwm--report
        (format "Turned %s %s" (if state "on" "off")
                (pcase command
                  ('exwm-floating-toggle-floating "floating")
                  ('exwm-layout-toggle-mode-line "mode line")
                  (_ "full screen")))
        (if state 'on 'off)))))

(defun emacsvox-exwm--window (target original &rest args)
  "Report changes to the original X window after TARGET calls ORIGINAL with ARGS."
  (if (or (not (ems-interactive-p target)) emacsvox-exwm--active)
      (apply original args)
    (let ((emacsvox-exwm--active t) (buffer (current-buffer))
          (before (emacsvox-exwm--state target)))
      (prog1 (apply original args)
        ;; Hiding a floating window selects a different buffer.
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (let ((after (emacsvox-exwm--state target)))
              (unless (eq before after)
                (emacsvox-exwm--window-result target after)))))))))

;;; Workspaces

(defconst emacsvox-exwm--workspace-commands
  '(exwm-workspace-switch exwm-workspace-switch-create exwm-workspace-switch-to-buffer
    exwm-workspace-move exwm-workspace-swap exwm-workspace-add exwm-workspace-delete))

(defun emacsvox-exwm--workspace-title (icon)
  "Read the current workspace label, frame title and ICON."
  (when-let* ((frame exwm-workspace--current)
              ((frame-live-p frame))
              (index (exwm-workspace--position frame)))
    (emacsvox-exwm--report
     (concat "Workspace " (funcall exwm-workspace-index-map index) ", "
             (emacsvox-speak--frame-title frame))
     icon)))

(defun emacsvox-exwm--workspace (target original &rest args)
  "Read the workspace actually selected or changed by TARGET.
Run ORIGINAL with ARGS.  The minibuffer already reads the workspace prompt."
  (if (or (not (ems-interactive-p target)) emacsvox-exwm--active)
      (apply original args)
    (let* ((emacsvox-exwm--active t)
           (start exwm-workspace--current)
           (before (copy-sequence exwm-workspace--list))
           (window (selected-window)) (buffer (window-buffer))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (values text)
              (or (equal (car values) "Created %s as workspace %d; switched from %d")
                  (and outer (funcall outer values text))))))
      (prog1 (apply original args)
        (cond
         ((cl-set-difference before exwm-workspace--list)
          (emacsvox-exwm--workspace-title 'close-object))
         ((cl-set-difference exwm-workspace--list before)
          (emacsvox-exwm--workspace-title 'open-object))
         ((not (equal before exwm-workspace--list))
          (emacsvox-exwm--workspace-title 'task-done))
         ((not (eq start exwm-workspace--current))
          (emacsvox-exwm--workspace-title 'select-object))
         ((or (not (eq window (selected-window))) (not (eq buffer (window-buffer))))
          (emacsvox-speak--window-destination 'select-object)))))))

(defun emacsvox-exwm--install-advice ()
  "Install feedback on loaded EXWM commands."
  (dolist (target (append emacsvox-exwm--window-commands emacsvox-exwm--workspace-commands))
    (when (and (fboundp target) (not (advice-member-p 'emacsvox target)))
      (advice-add target :around
                  (apply-partially (if (memq target emacsvox-exwm--window-commands)
                                       #'emacsvox-exwm--window
                                     #'emacsvox-exwm--workspace)
                                   target)
                  '((name . emacsvox))))))

(dolist (feature '(exwm exwm-floating exwm-input exwm-layout exwm-workspace))
  (eval `(with-eval-after-load ',feature
           (emacsvox-exwm--install-advice))))

;;; Additional Interactive Commands:
;; I bind this to s-/ via custom:

(defun emacsvox-exwm-workspace-cycle ()
  "Cycle to next workspace, with wrap-around"
  (interactive)
  (let ((start exwm-workspace--current)
        (count (length exwm-workspace--list))
        (index (exwm-workspace--position exwm-workspace--current)))
    (cl-assert (not (zerop count)) """Workspaces not set up correctly." t)
    (exwm-workspace-switch (% (1+ index) count))
    (unless (eq start exwm-workspace--current)
      (emacsvox-exwm--workspace-title 'select-object))))

;;; Orca Toggle:

(global-set-key (kbd "s-o") 'emacsvox-orca-toggle)

;;; Configure Hooks:

(defun emacsvox-exwm-mode-hook ()
  "EXWM Setup For Emacsvox"
  
  (define-key exwm-mode-map  emacsvox-prefix 'emacsvox-keymap)
  (emacsvox-keymap--bind-recovery
   exwm-mode-map 'exwm-input-send-simulation-key)
  (emacsvox-speak-frame-title))

(cl-declaim (special exwm-mode-hook))
(add-hook
 'exwm-mode-hook
 #'emacsvox-exwm-mode-hook)

(provide 'emacsvox-exwm)
;;;  end of file

                                        ; 
                                        ; 
                                        ;

;;; emacsvox-exwm.el ends here
