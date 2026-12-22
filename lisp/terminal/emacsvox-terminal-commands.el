;;; emacsvox-terminal-commands.el --- Control automatic terminal speech  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Apply overrides to the active session, including from its frozen review.
;; Start a new process with the saved defaults and automatic screen policies.

;;; Code:

(require 'emacsvox-terminal-settings)
(require 'emacsvox-terminal-transition)

(declare-function emacsvox-settings-integrations--terminal-choose
                  "emacsvox-settings-integrations" (kind &optional context))

(defvar emacsvox-terminal-review--source-buffer)

(defun emacsvox-terminal--reset-overrides ()
  "Resume automatic interpretation for the next process."
  (setq emacsvox-terminal--interpretation-paused nil
        emacsvox-terminal--alternate-screen-editing 'automatic
        emacsvox-terminal--alternate-screen-output 'automatic))

(defun emacsvox-terminal--control-buffer ()
  "Return the source controlled by the current terminal or review buffer."
  (cond
   ((emacsvox-terminal--buffer-p) (current-buffer))
   ((derived-mode-p 'emacsvox-terminal-review-mode)
    (if (and (buffer-live-p emacsvox-terminal-review--source-buffer)
             (with-current-buffer emacsvox-terminal-review--source-buffer
               (emacsvox-terminal--buffer-p)))
        emacsvox-terminal-review--source-buffer
      (user-error "The source terminal is no longer available")))
   (t (user-error "Open a supported terminal or its frozen review"))))

(defun emacsvox-terminal-toggle-interpretation-pause ()
  "Pause or resume automatic speech for the current terminal session.
Pause terminal output, application feedback and raw key echo.  Keys
still reach the terminal.  Explicit review remains available.  Resume
from the current screen without replaying updates.  This preserves your
profile and speech preferences.  From frozen review control the source
terminal."
  (interactive)
  (let (paused)
    (with-current-buffer (emacsvox-terminal--control-buffer)
      (emacsvox-terminal--interrupt-interaction 'pause)
      (setq paused (not emacsvox-terminal--interpretation-paused)
            emacsvox-terminal--interpretation-paused paused)
      (emacsvox-terminal--diagnose-output 'discarded (if paused 'paused 'resumed)))
    (emacsvox-terminal--submit
     (if paused "Terminal speech paused" "Terminal speech resumed")
     (emacsvox-terminal--facts 'command-interaction 'state-changed)
     'state-change 'button)
    paused))

(defvar-local emacsvox-terminal--autospeak-option nil
  "Earlier buffer-local option to keep in step with automatic feedback.")

(defun emacsvox-terminal--set-autospeak (enabled &optional option)
  "Set automatic feedback to ENABLED in this buffer.
An adapter with an existing OPTION can register it during setup."
  (when option (setq emacsvox-terminal--autospeak-option option))
  (when emacsvox-terminal--autospeak-option
    (set (make-local-variable emacsvox-terminal--autospeak-option) enabled))
  (setq-local emacsvox-terminal-autospeak enabled))

(defun emacsvox-terminal-toggle-autospeak (&optional argument)
  "Toggle automatic foreground feedback for this terminal.
With positive prefix ARGUMENT enable it; with zero or negative prefix disable
it.  Speech already sent may finish.  Explicit reading and input feedback
remain available.  This also works from the terminal's frozen review buffer."
  (interactive "P")
  (let ((terminal (emacsvox-terminal--control-buffer)) enabled)
    (with-current-buffer terminal
      (emacsvox-terminal--discard-automatic-feedback)
      (setq enabled (if argument (> (prefix-numeric-value argument) 0)
                      (not emacsvox-terminal-autospeak)))
      (emacsvox-terminal--set-autospeak enabled))
    (emacsvox-terminal--submit
     (format "Terminal automatic feedback %s" (if enabled "enabled" "disabled"))
     (emacsvox-terminal--facts 'command-interaction 'state-changed)
     'state-change 'button)
    enabled))

(defun emacsvox-terminal--set-progress-policy (kind value)
  "Set progress KIND to VALUE in the current terminal.
Drop a pending percentage if its timing changed.  A question or
result still needs to be heard."
  (let ((option (pcase-exhaustive kind
                  ('progress 'emacsvox-terminal-progress-feedback)
                  ('interval 'emacsvox-terminal-progress-interval))))
    (unless (equal value (symbol-value option))
      (when (and (eq (plist-get emacsvox-terminal--program :state) 'working)
                 (or (eq kind 'progress) (eq emacsvox-terminal-progress-feedback 'periodic)))
        (emacsvox-terminal--cancel-program))
      (set (make-local-variable option) value))))

(defun emacsvox-terminal--set-alternate-policy (kind value)
  "Set this process's KIND of alternate feedback to VALUE.
Use `automatic', t or nil for automatic, on or off."
  (unless (memq value '(automatic t nil)) (error "Unknown terminal feedback choice"))
  (pcase-exhaustive kind
    ('editing
     (unless (eq value emacsvox-terminal--alternate-screen-editing)
       (when (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)
         (emacsvox-terminal--cancel-deletion)
         (emacsvox-terminal--cancel-completion)
         (emacsvox-terminal--reset-editing 'row))
       (setq emacsvox-terminal--alternate-screen-editing value)))
    ('output
     (unless (eq value emacsvox-terminal--alternate-screen-output)
       (emacsvox-terminal--cancel-output-actions)
       (setq emacsvox-terminal--alternate-screen-output value))))
  value)

(defun emacsvox-terminal--toggle-alternate (kind argument)
  "Toggle KIND of feedback or apply prefix ARGUMENT to the source terminal."
  (let (enabled)
    (with-current-buffer (emacsvox-terminal--control-buffer)
      (let ((policy (if (eq kind 'editing) emacsvox-terminal--alternate-screen-editing
                      emacsvox-terminal--alternate-screen-output)))
        (setq enabled (if argument (> (prefix-numeric-value argument) 0)
                        (not (emacsvox-terminal--display-policy-p policy emacsvox-terminal--screen-snapshot))))
        (emacsvox-terminal--set-alternate-policy kind enabled)))
    (emacsvox-terminal--submit
     (format "%s on alternate screens %s" (if (eq kind 'editing) "Editing" "Output")
             (if enabled "on" "off"))
     (emacsvox-terminal--facts 'command-interaction 'state-changed)
     'state-change 'button)
    enabled))

(defun emacsvox-terminal-toggle-alternate-screen-editing (&optional argument)
  "Override automatic alternate-screen editing for this terminal session.
Automatic follows recognised tmux and GNU Screen shells, finder fields
and visible dialogue fields.  At a shell prompt, Up and Down read the
recalled command when it fits on the same row.
On also permits verified edits in other alternate screens.  Off suppresses
this editing feedback.  Output and editor profiles remain independent.
Toggle based on the current layout, or enable with a positive prefix
ARGUMENT and disable with zero or a negative prefix.  Use terminal settings
to return to Automatic.  Frozen review controls its source terminal."
  (interactive "P")
  (emacsvox-terminal--toggle-alternate 'editing argument))

(defun emacsvox-terminal-toggle-alternate-screen-output (&optional argument)
  "Override automatic alternate-screen output for this terminal session.
Automatic follows recognised tmux and GNU Screen windows.  On also
permits other layouts and enables sending an empty Return at a confirmed
line-mode shell prompt.  Other programs can imitate that prompt.
With foreground speech enabled, Automatic and On announce position
changes in every profile.  Switching numbered tmux or GNU Screen
windows includes the visible window name, which can contain private text.
Off suppresses alternate output.  Direct pages, controls and Git staging
questions still use foreground speech at normal or verbose detail.
Toggle based on the current layout, or enable with a positive prefix
ARGUMENT and disable with zero or a negative prefix.  Use terminal settings
to return to Automatic.  Frozen review controls its source terminal."
  (interactive "P")
  (emacsvox-terminal--toggle-alternate 'output argument))

(defun emacsvox-terminal-toggle-background-monitoring (&optional argument)
  "Toggle content-free background-output monitoring for this terminal.
With positive prefix ARGUMENT, enable monitoring; with zero or a negative
prefix, disable it.  The command also works from its frozen review buffer."
  (interactive "P")
  (let ((terminal (emacsvox-terminal--control-buffer))
        enabled-p)
    (with-current-buffer terminal
      (setq enabled-p
            (if argument
                (> (prefix-numeric-value argument) 0)
              (not emacsvox-terminal-monitor-background-output)))
      (emacsvox-terminal--clear-background-monitor-state)
      (setq-local emacsvox-terminal-monitor-background-output enabled-p))
    (emacsvox-terminal--submit
     (format "Background terminal monitoring %s"
             (if enabled-p "enabled" "disabled"))
     (emacsvox-terminal--facts 'command-interaction 'state-changed)
     'state-change 'button)
    enabled-p))

(defun emacsvox-terminal--verbosity-description (verbosity)
  "Return a concise human description of terminal VERBOSITY."
  (pcase verbosity
    ('terse
     "Terminal verbosity terse; routine output is retained for review")
    ('verbose
     (concat
      "Terminal verbosity verbose; bounded output, status, title, and "
      "directory changes are spoken"))
    (_ "Terminal verbosity normal; bounded output and status are spoken")))

(defun emacsvox-terminal-cycle-verbosity ()
  "Cycle terse, normal, and verbose policy for this terminal.
The command also works from the terminal's frozen review buffer."
  (interactive)
  (let ((terminal (emacsvox-terminal--control-buffer))
        verbosity)
    (with-current-buffer terminal
      (setq-local
       emacsvox-terminal-verbosity
       (pcase emacsvox-terminal-verbosity
         ('terse 'normal)
         ('normal 'verbose)
         (_ 'terse)))
      (setq verbosity emacsvox-terminal-verbosity))
    (emacsvox-terminal--submit
     (emacsvox-terminal--verbosity-description verbosity)
     (emacsvox-terminal--facts 'command-interaction 'state-changed)
     'state-change 'button)
    verbosity))

(defun emacsvox-terminal-select-application-profile ()
  "Choose Automatic, Terminal, Vim or Nano speech for this terminal.
Automatic follows the active pane.  The editor profiles read movement,
edits and visible prompts in local or remote sessions.  A manual choice
lasts until you leave the pane or application.  Browse with the arrows
and press Return to apply."
  (interactive)
  (let ((terminal (emacsvox-terminal--control-buffer)))
    (require 'emacsvox-settings-integrations)
    (emacsvox-settings-integrations--terminal-choose 'profile (list :source terminal))))

;; Keep existing bindings and command remappings working in every terminal.
(defalias 'emacsvox-eat-toggle-interpretation-pause #'emacsvox-terminal-toggle-interpretation-pause)
(defalias 'emacsvox-eat-toggle-autospeak #'emacsvox-terminal-toggle-autospeak)
(defalias 'emacsvox-eat-toggle-alternate-screen-editing #'emacsvox-terminal-toggle-alternate-screen-editing)
(defalias 'emacsvox-eat-toggle-alternate-screen-output #'emacsvox-terminal-toggle-alternate-screen-output)
(defalias 'emacsvox-eat-toggle-background-monitoring #'emacsvox-terminal-toggle-background-monitoring)
(defalias 'emacsvox-eat-cycle-verbosity #'emacsvox-terminal-cycle-verbosity)
(defalias 'emacsvox-eat-select-application-profile #'emacsvox-terminal-select-application-profile)

(provide 'emacsvox-terminal-commands)
;;; emacsvox-terminal-commands.el ends here
