;;; emacsvox-terminal-settings.el --- Speech preferences shared by terminal adapters  -*- lexical-binding: t; -*-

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

;; Share one set of defaults and buffer-local overrides across adapters.
;; Session controls are in emacsvox-terminal-commands.

;;; Code:

(require 'emacsvox-preamble)

(defgroup emacsvox-terminal nil
  "Speech access to Term, EAT and Ghostel terminals."
  :group 'emacsvox
  :prefix "emacsvox-terminal-")

;; Keep direct Customize access by the original name without listing a
;; duplicate group under Emacsvox.  Each option below adds its own entry.
(dolist (property '(group-documentation custom-prefix))
  (put 'emacsvox-eat property (get 'emacsvox-terminal property)))

(defun emacsvox-terminal--option-alias (old current)
  "Make OLD and CURRENT share one terminal option, including saved defaults.
Custom can record a value before the option exists.  Move that record
before the first defcustom so it is applied and saved just once."
  (dolist (entry (reverse (get old 'theme-value)))
    (let ((theme (car entry)))
      (custom-push-theme 'theme-value old theme 'reset)
      (unless (assq theme (get current 'theme-value))
        (custom-push-theme 'theme-value current theme 'set (cadr entry)))))
  (dolist (property '(saved-value saved-variable-comment customized-value
                      customized-variable-comment variable-comment))
    (when-let* ((value (get old property)))
      (unless (get current property) (put current property value))
      (put old property nil)))
  (defvaralias old current)
  (custom-add-to-group 'emacsvox-eat current 'custom-variable))

(defconst emacsvox-terminal--option-aliases
  '((emacsvox-eat-autospeak . emacsvox-terminal-autospeak)
    (emacsvox-eat-prompt-feedback . emacsvox-terminal-prompt-feedback)
    (emacsvox-eat-verbosity . emacsvox-terminal-verbosity)
    (emacsvox-eat-running-output . emacsvox-terminal-running-output)
    (emacsvox-eat-progress-feedback . emacsvox-terminal-progress-feedback)
    (emacsvox-eat-progress-interval . emacsvox-terminal-progress-interval)
    (emacsvox-eat-monitor-background-output . emacsvox-terminal-monitor-background-output))
  "Original names of the shared terminal preferences.")

(dolist (alias emacsvox-terminal--option-aliases)
  (emacsvox-terminal--option-alias (car alias) (cdr alias)))

(defun emacsvox-terminal--custom-arguments (arguments)
  "Resolve a legacy terminal name in Custom ARGUMENTS.
The single-option commands store properties on the symbol they receive.
Saving an alias directly would leave two entries in the Custom file."
  (if-let* ((option (alist-get (car arguments) emacsvox-terminal--option-aliases)))
      (cons option (cdr arguments))
    arguments))

(advice-add 'customize-set-variable :filter-args #'emacsvox-terminal--custom-arguments)
(advice-add 'customize-save-variable :filter-args #'emacsvox-terminal--custom-arguments)

(defcustom emacsvox-terminal-autospeak t
  "Whether this terminal produces automatic foreground feedback.
Only the selected terminal with keyboard focus speaks, while following its
live cursor or editing line input.  Turning this off discards local pending
feedback.  Speech already sent to Omnivox may finish.  Explicit reading, input
feedback, verbosity, and background monitoring remain independent."
  :type 'boolean
  :group 'emacsvox-terminal)

(make-variable-buffer-local 'emacsvox-terminal-autospeak)

(defcustom emacsvox-terminal-prompt-feedback 'text
  "Automatic feedback for recognised ready prompts in this terminal.
Read the prompt (`text', the default), play a ready cue (`earcon') or
stay silent (`silent').  This works at any verbosity with foreground
speech on.  It covers shell integration, the same prompt after clear,
and recognised Python and psql prompts.  Read prompt names the
interpreter and includes the visible database name for psql.
Inside a multiplexer, matching prompts need alternate-screen output.
Requests for more input have their own feedback."
  :type '(choice (const :tag "Ready cue" earcon)
                 (const :tag "Read prompt" text)
                 (const :tag "Silent" silent))
  :group 'emacsvox-terminal)

(make-variable-buffer-local 'emacsvox-terminal-prompt-feedback)

(defcustom emacsvox-terminal-verbosity 'normal
  "Amount of automatic feedback in Term, EAT and Ghostel.
At `terse', retain routine output and metadata for review but do not speak
them automatically.  `normal' speaks bounded command output and status, while
`verbose' additionally announces bounded terminal title and directory changes
and successful shell-command status when shell integration provides it.
Failure, lifecycle, bell, paste, and completion feedback remains available at
every level.  This option may be set buffer-locally for an individual
terminal."
  :type '(choice
          (const :tag "Terse" terse)
          (const :tag "Normal" normal)
          (const :tag "Verbose" verbose))
  :group 'emacsvox-terminal)

(make-variable-buffer-local 'emacsvox-terminal-verbosity)

(defcustom emacsvox-terminal-running-output 'groups
  "How to read output while a command runs in this terminal.
With foreground speech at normal or verbose detail, `groups' reads
short groups of completed lines.  `latest' gives occasional updates
from the newest line.  `all' queues observed lines in order and can
fall behind.  Large bursts have safety limits.  To control percentage
updates use `emacsvox-terminal-progress-feedback'.  In tmux and GNU
Screen, enable output in a recognised window as well.  Prompt
feedback is independent."
  :type '(choice (const :tag "Short groups" groups)
                 (const :tag "Latest line" latest)
                 (const :tag "All lines in order" all))
  :group 'emacsvox-terminal)

(make-variable-buffer-local 'emacsvox-terminal-running-output)

(defcustom emacsvox-terminal-progress-feedback 'milestones
  "How often to read progress in this terminal.
With foreground speech at normal or verbose detail, `milestones'
reads advances of ten percentage points and a final step to 100.
Updates are at least 1.5 seconds apart.  `periodic' reads changed
percentages at the interval in `emacsvox-terminal-progress-interval'.
`detailed' reads changes up to twice a second.  `off' leaves progress
available for explicit review.  Questions and results are independent."
  :type '(choice (const :tag "Off" off)
                 (const :tag "Milestones" milestones)
                 (const :tag "Periodic" periodic)
                 (const :tag "Detailed" detailed))
  :group 'emacsvox-terminal)

(make-variable-buffer-local 'emacsvox-terminal-progress-feedback)

(defcustom emacsvox-terminal-progress-interval 5
  "Minimum seconds between percentage updates in Periodic mode.
Only a new reading can trigger an update.  The first positive reading
does not have to wait for this interval."
  :type '(choice (const 2) (const 5) (const 10) (const 30))
  :group 'emacsvox-terminal)

(make-variable-buffer-local 'emacsvox-terminal-progress-interval)

(defcustom emacsvox-terminal-monitor-background-output nil
  "Whether this terminal cues output received while it is unselected.
Monitoring never speaks background terminal content or identity.  It plays a
rate-limited cue for quiesced text changes and reports the unread burst count
when the terminal is selected again."
  :type 'boolean
  :group 'emacsvox-terminal)

(make-variable-buffer-local 'emacsvox-terminal-monitor-background-output)

(provide 'emacsvox-terminal-settings)
;;; emacsvox-terminal-settings.el ends here
