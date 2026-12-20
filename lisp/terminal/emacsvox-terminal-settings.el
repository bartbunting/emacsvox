;;; emacsvox-terminal-settings.el --- Speech preferences shared by terminal adapters  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Keep the existing Custom names so saved defaults apply to each adapter.
;; Session controls are in emacsvox-terminal-commands.

;;; Code:

(require 'emacsvox-preamble)

(defgroup emacsvox-eat nil
  "Speech access to EAT and Ghostel terminals."
  :group 'emacsvox
  :prefix "emacsvox-eat-")

(defcustom emacsvox-eat-autospeak t
  "Whether this terminal produces automatic foreground feedback.
Only the selected terminal with keyboard focus speaks, while following its
live cursor or editing line input.  Turning this off discards local pending
feedback.  Speech already sent to Omnivox may finish.  Explicit reading, input
feedback, verbosity, and background monitoring remain independent."
  :type 'boolean
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-autospeak)

(defcustom emacsvox-eat-prompt-feedback 'text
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
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-prompt-feedback)

(defcustom emacsvox-eat-verbosity 'normal
  "Amount of automatic feedback in EAT and Ghostel.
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
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-verbosity)

(defcustom emacsvox-eat-running-output 'groups
  "How to read output while a command runs in this terminal.
With foreground speech at normal or verbose detail, `groups' reads
short groups of completed lines.  `latest' gives occasional updates
from the newest line.  `all' queues observed lines in order and can
fall behind.  Large bursts have safety limits.  To control percentage
updates use `emacsvox-eat-progress-feedback'.  In tmux and GNU
Screen, enable output in a recognised window as well.  Prompt
feedback is independent."
  :type '(choice (const :tag "Short groups" groups)
                 (const :tag "Latest line" latest)
                 (const :tag "All lines in order" all))
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-running-output)

(defcustom emacsvox-eat-progress-feedback 'milestones
  "How often to read progress in this EAT or Ghostel terminal.
With foreground speech at normal or verbose detail, `milestones'
reads advances of ten percentage points and a final step to 100.
Updates are at least 1.5 seconds apart.  `periodic' reads changed
percentages at the interval in `emacsvox-eat-progress-interval'.
`detailed' reads changes up to twice a second.  `off' leaves progress
available for explicit review.  Questions and results are independent."
  :type '(choice (const :tag "Off" off)
                 (const :tag "Milestones" milestones)
                 (const :tag "Periodic" periodic)
                 (const :tag "Detailed" detailed))
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-progress-feedback)

(defcustom emacsvox-eat-progress-interval 5
  "Minimum seconds between percentage updates in Periodic mode.
Only a new reading can trigger an update.  The first positive reading
does not have to wait for this interval."
  :type '(choice (const 2) (const 5) (const 10) (const 30))
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-progress-interval)

(defcustom emacsvox-eat-monitor-background-output nil
  "Whether this terminal cues output received while it is unselected.
Monitoring never speaks background terminal content or identity.  It plays a
rate-limited cue for quiesced text changes and reports the unread burst count
when the terminal is selected again."
  :type 'boolean
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-monitor-background-output)

(provide 'emacsvox-terminal-settings)
;;; emacsvox-terminal-settings.el ends here
