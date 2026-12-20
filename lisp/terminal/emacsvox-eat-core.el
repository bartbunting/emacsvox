;;; emacsvox-eat-core.el --- EAT lifecycle and observation coordination  -*- lexical-binding: t; -*-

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
;; Install EAT observers and coordinate process, display and profile changes.
;; Load `emacsvox-eat' rather than requiring this module directly.

;;; Code:

;;; Forward variable declarations:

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
(defvar emacsvox-eat-review--source-buffer)

;;   Required modules:

(eval-when-compile  (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-eat-scheduler)
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-live-p "eat" (object))
(declare-function eat-term-parameter "eat" (terminal parameter))
(declare-function eat-term-set-parameter "eat" (terminal parameter value))
;;;  Customization:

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

;;;  Lifecycle state:

(defvar-local emacsvox-eat--visual-command-origin-p nil
  "Non-nil when this process generation was launched by Eshell as visual.")

(defvar-local emacsvox-eat--eshell-output-owned-p nil
  "Non-nil until Eshell publishes the prompt after an EAT-owned command.")

(defvar-local emacsvox-eat--last-exited-process nil
  "Most recent EAT process whose exit was observed in this buffer.")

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

(defun emacsvox-eat--interrupt-interaction ()
  "Discard the pending interaction on Stop or inspection.
An application can still be drawing its first screen.  Do not promote
that late change to an unsolicited announcement.  Independent streaming
output remains eligible."
  (emacsvox-terminal--cancel-program)
  (emacsvox-eat--take-mux-request 'discard-prefix)
  (when (or emacsvox-eat--alternate-submission emacsvox-eat--activity-action
            (plist-get (emacsvox-eat--profile-evidence) :input) emacsvox-eat--completion-snapshot emacsvox-eat--deletion-intent
            emacsvox-eat--pending-user-input-p emacsvox-eat--recent-input
            emacsvox-eat--recent-navigation-intent emacsvox-eat--pending-alternate-screen-transitions
            emacsvox-eat--pending-window-origin)
    (emacsvox-eat--interrupt-activity-action 'force)
    (emacsvox-eat--cancel-quiescence)
    (emacsvox-eat--discard-automatic-feedback)
    (emacsvox-eat--diagnose-output 'discarded 'interrupted))
  (emacsvox-eat--cancel-terminal-action))

(defun emacsvox-eat--before-command ()
  "Cancel pending feedback on an explicit Stop in this terminal.
Other commands can interrupt speech internally while sending a key."
  (when (eq this-command 'tts-stop)
    (emacsvox-eat--interrupt-interaction)))

(defun emacsvox-eat--observe-screen ()
  "Capture and aggregate the current EAT screen without producing speech."
  ;; An echo split across updates can look like a progress indicator.
  ;; End the burst without retaining or classifying the protected row.
  (let* ((changed-origin (emacsvox-eat--check-origin))
         (before emacsvox-eat--outer-screen)
         (snapshot emacsvox-eat--screen-snapshot)
         (activity (emacsvox-eat--current-activity snapshot))
         (views (if (eq emacsvox-eat--output-skip-row-p 'protected)
                    (progn (emacsvox-eat--cancel-quiescence) nil)
                  (emacsvox-eat--mux-view
                   snapshot (or before snapshot)
                   (emacsvox-eat--layout-views (emacsvox-eat--capture-screen)
                                  (plist-get activity :direct) (or before snapshot))
                   (emacsvox-eat--mux-current-request) (float-time))))
         (new (plist-get views :active))
         (outer (plist-get views :outer))
         (control (plist-get new :mux-control))
         ;; A single redraw can both uncover a caption and move the
         ;; application cursor. Validate the old window before comparing.
         (old (or (and new before (not control) (not emacsvox-eat--pending-window-origin)
                       (not (plist-get views :drop-request))
                       (eq (plist-get (plist-get snapshot :mux-control) :kind) 'notice)
                       (emacsvox-eat--resume-notice-motion (plist-get snapshot :mux-control) before new outer))
                  snapshot))
         (prior (plist-get old :mux-control))
         (mux (and new (emacsvox-eat--mux-update
                        old new (unless (plist-get views :drop-request) (emacsvox-eat--mux-current-request)))))
         (navigation (and new (emacsvox-eat--current-navigation-intent)))
         (window-changed (emacsvox-eat--window-changed-p old new))
         (profile-origin (or emacsvox-eat--pending-profile-origin emacsvox-eat-application-profile))
         (inactive (and new (emacsvox-eat--inactive-refresh-p before old new outer)
                        (emacsvox-eat--automatic-eligible-p)))
         origin)
    (when (plist-get views :drop-request) (emacsvox-eat--take-mux-request))
    (when inactive (emacsvox-eat--publish-views snapshot outer))
    (when (and new (not inactive))
      (when (and (plist-get mux :changed)
                 (plist-get new :alternate-screen)
                 emacsvox-eat--alternate-screen-output
                 (not emacsvox-eat--interaction-interrupted)
                 (emacsvox-eat--automatic-eligible-p))
        ;; An empty Screen region already carries its new bounds. Keep
        ;; the starting rectangle until its removal or split settles.
        (setq origin (or emacsvox-eat--pending-window-origin (plist-get mux :origin))))
      ;; A failed move consumes the key without leaving the current pane.
      ;; Only repeat an identical notice in response to fresh input.
      (when (and (plist-get mux :motion)
                 (or (eq (plist-get mux :motion) 'new)
                     (and emacsvox-eat--recent-input
                          (<= (float-time) (caddr emacsvox-eat--recent-input)))
                     (plist-get (emacsvox-eat--profile-evidence) :input)))
        (emacsvox-eat--cancel-terminal-action)
        (setq navigation nil)
        (when (and emacsvox-eat--alternate-screen-output
                   (not emacsvox-eat--interaction-interrupted)
                   (emacsvox-eat--automatic-eligible-p))
          (setq origin (or origin (emacsvox-eat--window-locations old before)))))
      ;; Never compare the contents of two different panes.  A switch
      ;; away and back can fit inside a single settling interval.
      (when (and (plist-get old :alternate-screen)
                 (plist-get new :alternate-screen)
                 (or (not (equal (plist-get old :layout) (plist-get new :layout)))
                     (and window-changed
                          (or (emacsvox-eat--profile-reader)
                              (emacsvox-eat--window-locations new outer)))))
        (when (and emacsvox-eat--alternate-screen-output
                   (or emacsvox-eat--pending-window-origin (not emacsvox-eat--interaction-interrupted))
                   (equal (plist-get old :generation) (plist-get new :generation))
                   (emacsvox-eat--automatic-eligible-p))
          (setq origin (or origin emacsvox-eat--pending-window-origin
                           (emacsvox-eat--window-locations old before))))
        (emacsvox-eat--leave-display old before new outer)
        (emacsvox-eat--cancel-quiescence)
        (emacsvox-eat--diagnose-output 'discarded 'window-changed)
        (emacsvox-eat--discard-prompt)
        (setq old nil navigation nil window-changed nil)
        (emacsvox-eat--cancel-completion 'reset)
        (emacsvox-eat--forget-input-row)
        (emacsvox-eat--reset-feedback 'pane))
      (when (emacsvox-eat--resume-profile prior new outer)
        ;; Start with this window's own baseline.  A mode change in a
        ;; different window does not answer the key that changed windows.
        (setq origin (or origin emacsvox-eat--pending-window-origin))
        (emacsvox-eat--cancel-quiescence)
        (setq old nil))
      ;; Start a fresh burst from the destination.  Keep only the origin's
      ;; geometry and window identity across a multi-step redraw.
      (when origin
        (emacsvox-eat--begin-destination origin)
        (setq old new))
      ;; Protected input drops the previous screen.  Use the new screen as
      ;; its own baseline so only independently collected replies can speak.
      (when (and (null old)
                 (or emacsvox-eat--collected-output
                     emacsvox-eat--unfinished-output
                     emacsvox-eat--pending-prompt))
        (setq old new))
      ;; An application can exit while its terminal is in the background.
      (when (and (plist-get old :alternate-screen)
                 (not (plist-get new :alternate-screen))
                 (not (plist-get (emacsvox-eat--profile-evidence) :temporary)))
        (emacsvox-eat--leave-application)
        (setq navigation nil))
      (when (and (emacsvox-eat--profile-reader)
                 (not (and (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p))))
        (emacsvox-eat--profile-call :reset))
      (emacsvox-eat--check-burst-eligibility)
      (setq new (emacsvox-eat--track-activity old new))
      ;; A temporary notice or a resize can hide a caption.  Cancel
      ;; outstanding actions without losing the pager's recovery state.
      (when (and window-changed
                 (eq emacsvox-eat-application-profile 'terminal)
                 (or emacsvox-eat--alternate-submission emacsvox-eat--completion-snapshot
                     emacsvox-eat--activity-action
                     emacsvox-eat--deletion-intent emacsvox-eat--pending-navigation-intent
                     emacsvox-eat--input-start-row emacsvox-eat--recent-input navigation))
        ;; An initial clear can erase the caption before the new display
        ;; arrives.  Drop the caller without silencing an independently
        ;; recognisable application on the next frame.
        (when (and (eq (plist-get emacsvox-eat--activity-action :operation) 'launch)
                   (equal (plist-get old :size) (plist-get new :size))
                   (not (or control prior (plist-get (emacsvox-eat--application-area new) :window))))
          (emacsvox-eat--cancel-activity-action))
        (emacsvox-eat--cancel-terminal-action)
        (emacsvox-eat--diagnose-output 'discarded 'window-changed)
        (setq navigation nil)
        (emacsvox-eat--forget-input-row))
      (setq navigation (emacsvox-eat--navigation-for-update old new navigation))
      (when (eq emacsvox-eat-application-profile 'terminal)
        (setq new (emacsvox-eat--observe-activity old new (emacsvox-eat--automatic-eligible-p)))
        (when-let* ((question (emacsvox-eat--continue-question old new emacsvox-eat--alternate-submission)))
          (setq new (plist-put new :reply-question question)))
        (when (or (emacsvox-eat--capturing-activity new) (plist-get new :activity-exit))
          ;; Part-height applications draw in the main buffer. Never
          ;; treat a preview, list or query redraw as shell output.
          (emacsvox-eat--clear-collected-output)
          (setq navigation nil)
          (emacsvox-eat--take-navigation)
          (unless (plist-get old :activity)
            (emacsvox-eat--cancel-completion)
            (emacsvox-eat--cancel-deletion)
            (emacsvox-eat--take-input-echo)))
        (emacsvox-eat--follow-application old new)
        (when (emacsvox-eat--profile-reader) (setq navigation nil)))
      (emacsvox-eat--remember-profile-change profile-origin origin)
      (cl-incf emacsvox-eat--update-serial)
      (emacsvox-eat--publish-views new outer)
      (when emacsvox-eat--alternate-submission
        (emacsvox-eat--check-alternate-display old new))
      ;; Invalidate the old screen before deciding whether to announce
      ;; the transition.  A background terminal can change applications.
      (when (and old (not (eq (plist-get old :alternate-screen)
                              (plist-get new :alternate-screen))))
        (when-let* ((evidence (emacsvox-eat--profile-evidence))
                    ((not (or (plist-get evidence :resuming) (plist-get evidence :temporary)))))
          (emacsvox-eat--profile-call :reset))
        (emacsvox-eat--record-transition new)
        (emacsvox-eat--cancel-completion 'reset)
        (emacsvox-eat--cancel-deletion)
        (setq navigation nil)
        (emacsvox-eat--reset-editing 'screen)
        (emacsvox-eat--reset-feedback 'screen))
      (let ((evidence (emacsvox-eat--profile-evidence)))
        (emacsvox-eat--aggregate-screen (unless changed-origin old) new navigation
                           (plist-get evidence :input) (plist-get evidence :unchanged))))))

(defun emacsvox-eat--window-selection-changed (window)
  "Report unread terminal output when WINDOW selects this EAT buffer."
  (if (and (window-live-p window)
           (eq window (selected-window))
           (emacsvox-eat--selected-buffer-p))
      (progn
        (emacsvox-eat--commit-background-output-burst)
        (emacsvox-eat--present-unread-output-count))
    (emacsvox-eat--check-foreground)))

(defun emacsvox-eat--clear-sensitive-screen-state (&optional protected reset)
  "Forget display content, remaining in PROTECTED input when requested.
A process RESET also releases content-free records such as bell timing."
  (emacsvox-eat--discard-automatic-feedback)
  (emacsvox-terminal--clear-program)
  (emacsvox-eat--release-origin)
  (emacsvox-eat--clear-prompt-state)
  (emacsvox-eat--forget-input-echo)
  (emacsvox-eat--profile-call :reset)
  (emacsvox-eat--kill-review-buffer)
  (emacsvox-eat--clear-background-monitor-state)
  (emacsvox-eat--cancel-quiescence)
  (emacsvox-eat--cancel-completion 'reset)
  (emacsvox-eat--cancel-deletion)
  (emacsvox-eat--cancel-activity-action)
  (emacsvox-eat--publish-views nil nil)
  (emacsvox-eat--reset-display-scope protected)
  (emacsvox-eat--forget-interaction reset)
  (emacsvox-eat--reset-editing (if reset 'process 'row))
  (emacsvox-eat--reset-feedback (if reset 'process 'protected)))

(defun emacsvox-eat--clear-transient-state ()
  "Clear asynchronous EAT interaction state in the current buffer."
  (emacsvox-eat--clear-sensitive-screen-state nil 'reset)
  (setq emacsvox-eat--interpretation-paused nil
        emacsvox-eat--alternate-screen-editing 'automatic
        emacsvox-eat--alternate-screen-output 'automatic
        emacsvox-eat--visual-command-origin-p nil)
  (emacsvox-eat--begin-interaction))

(defun emacsvox-eat--advance-generation ()
  "Invalidate asynchronous state and advance the current EAT generation."
  (emacsvox-eat--clear-transient-state)
  (setq emacsvox-eat--generation (1+ emacsvox-eat--generation))
  emacsvox-eat--generation)

(defun emacsvox-terminal--bell ()
  "Record the terminal bell after the emulator handles it.
A bell can be the entire response to a deletion at the input boundary.
Do not also echo the character at point."
  (emacsvox-eat--take-input-echo)
  (emacsvox-eat--cancel-deletion)
  (emacsvox-eat--present-bell (emacsvox-eat--retain-bell)))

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

(defun emacsvox-eat--process-started (process &optional quiet-start-p)
  "Start a new EAT generation for PROCESS."
  (let ((restart-p (> emacsvox-eat--generation 0))
        (visual-command-p (emacsvox-eat--eshell-visual-command-p)))
    (emacsvox-eat--advance-generation)
    (setq emacsvox-eat--active-process process
          emacsvox-eat--visual-command-origin-p visual-command-p
          emacsvox-eat--last-exited-process nil)
    (emacsvox-eat--install-bell-observer)
    ;; EAT creates and redisplays the terminal before its exec hook.  Retain
    ;; that empty public screen so even a command's first output is diffable.
    (let ((views (emacsvox-eat--layout-views (emacsvox-eat--capture-screen))))
      (emacsvox-eat--publish-views (plist-get views :active) (plist-get views :outer)))
    ;; Initial creation already has the `eat' opening announcement.  A later
    ;; exec in the same terminal needs its own lifecycle boundary.
    (when (and (not quiet-start-p) emacsvox-eat-autospeak
               (emacsvox-eat--foreground-p))
      (cond
       (visual-command-p
        (emacsvox-eat--submit
         "Eshell visual command started"
         (emacsvox-eat--facts 'command-interaction 'operation-started)
         'state-change 'open-object))
       (restart-p
        (emacsvox-eat--submit
         "Terminal process restarted"
         (emacsvox-eat--facts 'command-interaction 'operation-started)
         'state-change 'open-object))))))

(defun emacsvox-eat--process-exited (process)
  "End the EAT generation belonging to PROCESS.
Ignore a stale or duplicate exit after another process has become active."
  (when
      (and
       (not (eq process emacsvox-eat--last-exited-process))
       (or
        (null emacsvox-eat--active-process)
        (eq process emacsvox-eat--active-process)))
    (let ((visual-command-p emacsvox-eat--visual-command-origin-p))
      ;; EAT drains and redisplays final process output before deleting the
      ;; terminal and running this hook.  Finish a burst observed at the live
      ;; cursor before generation invalidation cancels it.
      (emacsvox-eat--flush-quiescence-before-exit)
      (emacsvox-eat--advance-generation)
      (setq emacsvox-eat--active-process nil
            emacsvox-eat--last-exited-process process)
      (when (and emacsvox-eat-autospeak (emacsvox-eat--foreground-p))
        (let* ((status (process-status process))
               (exit-status
                (and
                 (memq status '(exit signal))
                 (process-exit-status process)))
               (normal-p
                (or
                 (eq status 'closed)
                 (and
                  (eq status 'exit)
                  (integerp exit-status)
                  (zerop exit-status))))
               (subject
                (if visual-command-p
                    "Eshell visual command"
                  "Terminal process"))
               (content
                (cond
                 (normal-p (concat subject " exited"))
                 ((eq status 'signal)
                  (if (integerp exit-status)
                      (format "%s ended by signal %d" subject exit-status)
                    (concat subject " ended by signal")))
                 ((integerp exit-status)
                  (format "%s exited with status %d" subject exit-status))
                 (t (concat subject " ended")))))
          (emacsvox-eat--submit
           content
           (emacsvox-eat--facts
            'command-interaction 'command-process-exited 'process-exit
            (when (integerp exit-status)
              (list :command-exit-status exit-status)))
           'notification
           (if normal-p 'close-object 'warn-user)))))))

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
    (emacsvox-eat--advance-generation)))

(defun emacsvox-eat--eshell-process-exited ()
  "Finish observation for EAT's terminal embedded in Eshell."
  (if emacsvox-eat--active-process
      (emacsvox-eat--process-exited emacsvox-eat--active-process)
    (emacsvox-eat--advance-generation)))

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
                   (local-variable-p 'emacsvox-eat--generation))
          (emacsvox-eat--advance-generation))))))

(defun emacsvox--advice-eat-reset-before (&rest _)
  "Invalidate pending EAT speech state before resetting the terminal."
  (emacsvox-eat--advance-generation))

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
;;; Eat Setup:

(defun emacsvox-eat--concealed-character-p (position &optional _insertion-end)
  "Use the ordinary masked character response for a concealed terminal POSITION."
  (and (local-variable-p 'emacsvox-eat--generation)
       (<= (point-min) position)
       (< position (point-max))
       (memq 'concealed (plist-get (emacsvox-eat--style-at position) :traits))))

(defun emacsvox-eat--protect-source (original start end &optional buffer)
  "Blank concealed cells in ORIGINAL's speech copy of START to END in BUFFER.
Mask at extraction so word spelling, point indication and partial lines all
use the same protected text, including when inspecting scrollback."
  (let ((text (funcall original start end buffer)))
    (with-current-buffer (or buffer (current-buffer))
      ;; Embedded EAT output can stay in Eshell after the terminal exits.
      (if (local-variable-p 'emacsvox-eat--generation)
          (emacsvox-eat--redact-concealed-text
           text (emacsvox-eat--style-runs (min start end) (max start end)))
        text))))

(advice-add 'emacsvox-speak--line-condition :around #'emacsvox-eat--line-condition)
(advice-add 'emacsvox-aural--password-at-p :after-until #'emacsvox-eat--concealed-character-p)
(advice-add 'emacsvox-aural-source-substring :around #'emacsvox-eat--protect-source)

(defun emacsvox-terminal--setup (adapter)
  "Attach ADAPTER and start session and focus tracking for this buffer."
  (emacsvox-terminal--attach adapter)
  (unless (local-variable-p 'emacsvox-eat--generation)
    (setq-local emacsvox-eat--generation 0
                emacsvox-eat--active-process
                (get-buffer-process (current-buffer))
                emacsvox-eat--last-exited-process nil))
  (add-hook 'window-selection-change-functions
            #'emacsvox-eat--window-selection-changed nil t)
  (add-hook 'window-buffer-change-functions
            #'emacsvox-eat--window-selection-changed nil t)
  (add-hook 'pre-command-hook #'emacsvox-eat--before-command nil t)
  (add-hook 'post-command-hook #'emacsvox-eat--check-foreground nil t)
  (add-hook 'kill-buffer-hook #'emacsvox-eat--kill-review-buffer nil t)
  (add-hook 'change-major-mode-hook #'emacsvox-eat--kill-review-buffer nil t)
  (add-hook 'kill-buffer-hook #'emacsvox-eat--clear-transient-state nil t)
  (add-hook 'change-major-mode-hook #'emacsvox-eat--clear-transient-state nil t))

(defun emacsvox-eat--setup-buffer-state ()
  "Install session tracking and EAT's bell and prefix bindings."
  (require 'emacsvox-eat-display)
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
  (setq-local emacsvox-aural-module 'eat
              emacsvox-aural-source-transform-function #'emacsvox-eat--speech-text)
  (emacsvox-eat--setup-buffer-state))

(defun emacsvox-eat--control-buffer ()
  "Return the source controlled by the current terminal or review buffer."
  (cond
   ((emacsvox-eat--terminal-buffer-p) (current-buffer))
   ((derived-mode-p 'emacsvox-eat-review-mode)
    (if (and (buffer-live-p emacsvox-eat-review--source-buffer)
             (with-current-buffer emacsvox-eat-review--source-buffer
               (emacsvox-eat--terminal-buffer-p)))
        emacsvox-eat-review--source-buffer
      (user-error "The source terminal is no longer available")))
   (t (user-error "Open an EAT or Ghostel terminal or a frozen review"))))

(defun emacsvox-eat-toggle-interpretation-pause ()
  "Pause or resume automatic speech for the current terminal session.
Pause terminal output, application feedback and raw key echo.  Keys
still reach the terminal.  Explicit review remains available.  Resume
from the current screen without replaying updates.  This preserves your
profile and speech preferences.  From frozen review control the source
terminal."
  (interactive)
  (let (paused)
    (with-current-buffer (emacsvox-eat--control-buffer)
      (emacsvox-eat--discard-automatic-feedback)
      (emacsvox-eat--cancel-quiescence)
      (emacsvox-eat--cancel-terminal-action)
      (emacsvox-eat--profile-call :reset)
      (setq paused (not emacsvox-eat--interpretation-paused)
            emacsvox-eat--interpretation-paused paused)
      (emacsvox-eat--forget-input-row)
      (emacsvox-eat--interrupt-activity-action 'force)
      (emacsvox-eat--diagnose-output 'discarded (if paused 'paused 'resumed)))
    (emacsvox-eat--submit
     (if paused "Terminal speech paused" "Terminal speech resumed")
     (emacsvox-eat--facts 'command-interaction 'state-changed)
     'state-change 'button)
    paused))

(defun emacsvox-eat-toggle-autospeak (&optional argument)
  "Toggle automatic foreground feedback for this terminal.
With positive prefix ARGUMENT enable it; with zero or negative prefix disable
it.  Speech already sent may finish.  Explicit reading and input feedback
remain available.  This also works from the terminal's frozen review buffer."
  (interactive "P")
  (let ((terminal (emacsvox-eat--control-buffer)) enabled)
    (with-current-buffer terminal
      (emacsvox-eat--discard-automatic-feedback)
      (setq-local emacsvox-eat-autospeak
                  (if argument (> (prefix-numeric-value argument) 0)
                    (not emacsvox-eat-autospeak)))
      (setq enabled emacsvox-eat-autospeak))
    (emacsvox-eat--submit
     (format "Terminal automatic feedback %s" (if enabled "enabled" "disabled"))
     (emacsvox-eat--facts 'command-interaction 'state-changed)
     'state-change 'button)
    enabled))

(defun emacsvox-eat--set-progress-policy (kind value)
  "Set progress KIND to VALUE in the current terminal.
Drop a pending percentage if its timing changed.  A question or
result still needs to be heard."
  (let ((option (pcase-exhaustive kind
                  ('progress 'emacsvox-eat-progress-feedback)
                  ('interval 'emacsvox-eat-progress-interval))))
    (unless (equal value (symbol-value option))
      (when (and (eq (plist-get emacsvox-terminal--program :state) 'working)
                 (or (eq kind 'progress) (eq emacsvox-eat-progress-feedback 'periodic)))
        (emacsvox-terminal--cancel-program))
      (set (make-local-variable option) value))))

(defun emacsvox-eat--set-alternate-policy (kind value)
  "Set this process's KIND of alternate feedback to VALUE.
Use `automatic', t or nil for automatic, on or off."
  (unless (memq value '(automatic t nil)) (error "Unknown terminal feedback choice"))
  (pcase-exhaustive kind
    ('editing
     (unless (eq value emacsvox-eat--alternate-screen-editing)
       (when (plist-get emacsvox-eat--screen-snapshot :alternate-screen)
         (emacsvox-eat--cancel-deletion)
         (emacsvox-eat--cancel-completion)
         (emacsvox-eat--reset-editing 'row))
       (setq emacsvox-eat--alternate-screen-editing value)))
    ('output
     (unless (eq value emacsvox-eat--alternate-screen-output)
       (emacsvox-eat--cancel-output-actions)
       (setq emacsvox-eat--alternate-screen-output value))))
  value)

(defun emacsvox-eat--toggle-alternate (kind argument)
  "Toggle KIND of feedback or apply prefix ARGUMENT to the source terminal."
  (let (enabled)
    (with-current-buffer (emacsvox-eat--control-buffer)
      (let ((policy (if (eq kind 'editing) emacsvox-eat--alternate-screen-editing
                      emacsvox-eat--alternate-screen-output)))
        (setq enabled (if argument (> (prefix-numeric-value argument) 0)
                        (not (emacsvox-eat--display-policy-p policy emacsvox-eat--screen-snapshot))))
        (emacsvox-eat--set-alternate-policy kind enabled)))
    (emacsvox-eat--submit
     (format "%s on alternate screens %s" (if (eq kind 'editing) "Editing" "Output")
             (if enabled "on" "off"))
     (emacsvox-eat--facts 'command-interaction 'state-changed)
     'state-change 'button)
    enabled))

(defun emacsvox-eat-toggle-alternate-screen-editing (&optional argument)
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
  (emacsvox-eat--toggle-alternate 'editing argument))

(defun emacsvox-eat-toggle-alternate-screen-output (&optional argument)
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
  (emacsvox-eat--toggle-alternate 'output argument))

(defun emacsvox-eat-toggle-background-monitoring (&optional argument)
  "Toggle content-free background-output monitoring for this terminal.
With positive prefix ARGUMENT, enable monitoring; with zero or a negative
prefix, disable it.  The command also works from its frozen review buffer."
  (interactive "P")
  (let ((terminal (emacsvox-eat--control-buffer))
        enabled-p)
    (with-current-buffer terminal
      (setq enabled-p
            (if argument
                (> (prefix-numeric-value argument) 0)
              (not emacsvox-eat-monitor-background-output)))
      (emacsvox-eat--clear-background-monitor-state)
      (setq-local emacsvox-eat-monitor-background-output enabled-p))
    (emacsvox-eat--submit
     (format "Background terminal monitoring %s"
             (if enabled-p "enabled" "disabled"))
     (emacsvox-eat--facts 'command-interaction 'state-changed)
     'state-change 'button)
    enabled-p))

(defun emacsvox-eat--verbosity-description (verbosity)
  "Return a concise human description of terminal VERBOSITY."
  (pcase verbosity
    ('terse
     "Terminal verbosity terse; routine output is retained for review")
    ('verbose
     (concat
      "Terminal verbosity verbose; bounded output, status, title, and "
      "directory changes are spoken"))
    (_ "Terminal verbosity normal; bounded output and status are spoken")))

(defun emacsvox-eat-cycle-verbosity ()
  "Cycle terse, normal, and verbose policy for this terminal.
The command also works from the terminal's frozen review buffer."
  (interactive)
  (let ((terminal (emacsvox-eat--control-buffer))
        verbosity)
    (with-current-buffer terminal
      (setq-local
       emacsvox-eat-verbosity
       (pcase emacsvox-eat-verbosity
         ('terse 'normal)
         ('normal 'verbose)
         (_ 'terse)))
      (setq verbosity emacsvox-eat-verbosity))
    (emacsvox-eat--submit
     (emacsvox-eat--verbosity-description verbosity)
     (emacsvox-eat--facts 'command-interaction 'state-changed)
     'state-change 'button)
    verbosity))

(defun emacsvox-eat--check-foreground ()
  "Discard automatic feedback when this terminal loses eligibility."
  (let ((live (and (emacsvox-eat--foreground-p)
                   (emacsvox-eat--following-live-p))))
    (when live (emacsvox-eat--check-origin))
    ;; Requested input feedback can outlive autospeak, but belongs only to
    ;; the live terminal where the key was pressed.
    (unless live
      (emacsvox-eat--discard-stale-focus)
      (emacsvox-eat--profile-call :reset)
      (emacsvox-eat--cancel-terminal-action))
    (unless (and live emacsvox-eat-autospeak (not emacsvox-eat--interpretation-paused))
      (emacsvox-eat--discard-automatic-feedback))))

(defun emacsvox-eat--foreground-context-changed (&rest _)
  "Recheck initialized terminals after window, minibuffer, or frame changes."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (local-variable-p 'emacsvox-eat--generation)
        (emacsvox-eat--check-foreground)))))

(add-hook 'window-selection-change-functions
          #'emacsvox-eat--foreground-context-changed)
;; On Emacs 30 the buffer-local hook only runs in the incoming buffer.
;; Recheck focus when a window leaves a terminal without losing selection.
(when (< emacs-major-version 31)
  (add-hook 'window-buffer-change-functions
            #'emacsvox-eat--foreground-context-changed))
(add-hook 'minibuffer-setup-hook #'emacsvox-eat--foreground-context-changed)
(add-function :after after-focus-change-function
              #'emacsvox-eat--foreground-context-changed)

;;; Speech-Enable Terminal Emulation:

(defun emacsvox-eat-update-hook ()
  "Speak an EAT update when its buffer is selected."
  (emacsvox-eat--install-bell-observer)
  (emacsvox-terminal--update))

(defun emacsvox-terminal--update ()
  "Observe one completed redraw and route any feedback to its owner."
  (if emacsvox-eat--secure-input-active-p
      (emacsvox-eat--clear-sensitive-screen-state t)
    (let ((selected-p (emacsvox-eat--selected-buffer-p))
          (old emacsvox-eat--screen-snapshot))
      (when (and selected-p emacsvox-eat-monitor-background-output)
        (emacsvox-eat--commit-background-output-burst)
        (emacsvox-eat--present-unread-output-count))
      (emacsvox-eat--observe-screen)
      (if (not selected-p)
          (progn
            (emacsvox-eat--cancel-completion)
            (emacsvox-eat--cancel-deletion)
            (emacsvox-eat--take-input-echo)
            (when (and emacsvox-eat-monitor-background-output
                       (emacsvox-eat--background-output-change-p
                        old emacsvox-eat--screen-snapshot))
              (emacsvox-eat--schedule-background-output-burst)))
        (let* ((emacsvox-show-point t)
               (cursor (emacsvox-terminal--cursor)))
          (if (or (emacsvox-eat--capturing-activity emacsvox-eat--screen-snapshot)
                  (plist-get emacsvox-eat--screen-snapshot :mux-control))
              (emacsvox-eat--speak-field-change old emacsvox-eat--screen-snapshot)
            (emacsvox-eat--speak-input-correlated-update cursor old emacsvox-eat--pending-screen-diff)))))))

(provide 'emacsvox-eat-core)

;;; emacsvox-eat-core.el ends here
