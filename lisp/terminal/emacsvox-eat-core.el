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
;; Lifecycle, foreground policy, timers, and observation coordination for EAT.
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
(defvar eat-trace-mode)
(defvar eshell-parent-buffer)
(defvar emacsvox-eat-review--source-buffer)

;;   Required modules:

(eval-when-compile  (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-eat-screen)
(require 'emacsvox-eat-output)
(require 'emacsvox-eat-pager)
(require 'emacsvox-eat-activity)
(declare-function emacsvox-eat--speak-field-change "emacsvox-eat-input" (old new))
(require 'emacsvox-eat-focus)
(require 'emacsvox-eat-presentation)
(require 'emacsvox-eat-tmux)
(require 'emacsvox-eat-gnu-screen)
(autoload 'emacsvox-eat--vim-settled "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-unchanged-input-p "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-shell-return-p "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-reset "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-install-input-keys "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-entry-prompt "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-forget-input "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-record-key "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-cursor-line "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-visible-p "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-display-p "emacsvox-eat-vim")
(autoload 'emacsvox-eat--vim-resuming-p "emacsvox-eat-vim")
(defvar emacsvox-eat--vim-keys nil)
(defvar emacsvox-eat--vim-shell-command-until)
(defvar-local emacsvox-eat--vim-suspended nil
  "Wait for fresh editor evidence after the active terminal window changes.")
(eval-when-compile (require 'eat "eat" 'no-error))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-live-p "eat" (object))
(declare-function eat-term-parameter "eat" (terminal parameter))
(declare-function eat-term-set-parameter "eat" (terminal parameter value))
(declare-function emacsvox-eat--cancel-completion "emacsvox-eat-input" ())
(declare-function emacsvox-eat--cancel-deletion "emacsvox-eat-input" ())
(declare-function emacsvox-eat--wrapped-row-limit "emacsvox-eat-input" (screen &optional forward))
(declare-function emacsvox-eat--completion-current-p "emacsvox-eat-input" ())
(declare-function emacsvox-eat--completion-repeated-p
                  "emacsvox-eat-input" (completion))
(declare-function emacsvox-eat--current-deletion-intent
                  "emacsvox-eat-input" ())
(declare-function emacsvox-eat--current-navigation-intent
                  "emacsvox-eat-input" ())
(declare-function emacsvox-eat--resume-notice-motion "emacsvox-eat-input" (prior before new))
(declare-function emacsvox-eat--deletion-intent-current-p
                  "emacsvox-eat-input" (intent))
(declare-function emacsvox-eat--kill-review-buffer
                  "emacsvox-eat-review" ())
(declare-function emacsvox-eat--merge-pending-navigation-intent
                  "emacsvox-eat-input" (intent))
(declare-function emacsvox-eat--navigation-intent-current-p
                  "emacsvox-eat-input" (intent))
(declare-function emacsvox-eat--pending-completion-output
                  "emacsvox-eat-input" (snapshot))
(declare-function emacsvox-eat--pending-inline-completion
                  "emacsvox-eat-input" (snapshot))
(declare-function emacsvox-eat--present-completion-output
                  "emacsvox-eat-input" (completion))
(declare-function emacsvox-eat--present-inline-completion
                  "emacsvox-eat-input" (text))
(declare-function emacsvox-eat--present-observed-deletion
                  "emacsvox-eat-input" (intent snapshot))
(declare-function emacsvox-eat--speak-input-correlated-update
                  "emacsvox-eat-input" (cursor previous))

;;;  Customization:

(defgroup emacsvox-eat nil
  "Speech access to EAT terminals."
  :group 'emacsvox
  :prefix "emacsvox-eat-")

(defcustom emacsvox-eat-autospeak t
  "Whether this terminal produces automatic foreground feedback.
Only the selected terminal with keyboard focus speaks, while following its
live cursor or editing line input.  Turning this off discards local pending
feedback; speech already sent to Omnivox may finish.  Explicit reading, input
feedback, verbosity, and background monitoring remain independent."
  :type 'boolean
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-autospeak)

(defcustom emacsvox-eat-prompt-feedback 'text
  "Automatic feedback for ready shell prompts in this EAT terminal.
Read the prompt (`text', the default), play a ready cue (`earcon') or
stay silent (`silent').  This works at any verbosity with foreground
speech on.  It covers shell integration, the same prompt after clear
and matching prompts when alternate-screen output is enabled.
Other main-screen prompts and questions count as ordinary output."
  :type '(choice (const :tag "Ready cue" earcon)
                 (const :tag "Read prompt" text)
                 (const :tag "Silent" silent))
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-prompt-feedback)

(defcustom emacsvox-eat-verbosity 'normal
  "Amount of automatic feedback produced for EAT terminals.
At `terse', retain routine output and metadata for review but do not speak
them automatically.  `normal' speaks bounded command output and status, while
`verbose' additionally announces bounded terminal title and directory changes
and successful shell-command status when EAT shell integration provides it.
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
  "How to read output while a command runs in this EAT terminal.
With foreground speech at normal or verbose detail, `groups' reads
short groups of completed lines.  `latest' gives occasional updates
from the newest line.  `all' queues observed lines in order and can
fall behind.  Large bursts have safety limits and progress bars stay
quiet.  In tmux and GNU Screen, output must also be enabled in a
recognised window.  Prompt feedback is independent."
  :type '(choice (const :tag "Short groups" groups)
                 (const :tag "Latest line" latest)
                 (const :tag "All lines in order" all))
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-running-output)

(defcustom emacsvox-eat-monitor-background-output nil
  "Whether this EAT buffer cues output received while it is unselected.
Monitoring never speaks background terminal content or identity.  It plays a
rate-limited cue for quiesced text changes and reports the unread burst count
when the terminal is selected again."
  :type 'boolean
  :group 'emacsvox-eat)

(make-variable-buffer-local 'emacsvox-eat-monitor-background-output)

;;;  Lifecycle state:

(defvar-local emacsvox-eat-application-profile 'terminal
  "Speech profile handling the current EAT input, either `terminal' or `vim'.")

(defvar-local emacsvox-eat--profile-choice 'automatic
  "Follow the active display or temporarily use `terminal' or `vim'.")

(defvar-local emacsvox-eat--profile-scope 0
  "Identity of the pane or application to which a menu choice applies.")

(defvar-local emacsvox-eat--unzoomed-location nil
  "Last pane geometry before zoom, without terminal text or window titles.")

(defvar-local emacsvox-eat--profile-caller nil
  "Shell fingerprints for this editor, or `unknown' without a caller.
Keep this while Terminal overrides Vim.  Never keep the prompt or command.")

(defvar-local emacsvox-eat--pending-profile-origin nil
  "Effective reader before the first profile change in this update burst.")

(defvar-local emacsvox-eat--alternate-screen-editing 'automatic
  "Policy for alternate editing, automatic, t to opt in, or nil to opt out.")

(defvar-local emacsvox-eat--generation 0
  "Monotonic identity for the current EAT terminal presentation.")

(defvar-local emacsvox-eat--active-process nil
  "Process associated with the current EAT generation.")

(defvar-local emacsvox-eat--exit-follow-window nil
  "Window following the cursor before final output, or `review' if none.")

(defvar-local emacsvox-eat--visual-command-origin-p nil
  "Non-nil when this process generation was launched by Eshell as visual.")

(defvar-local emacsvox-eat--eshell-output-owned-p nil
  "Non-nil until Eshell publishes the prompt after an EAT-owned command.")

(defvar-local emacsvox-eat--last-exited-process nil
  "Most recent EAT process whose exit was observed in this buffer.")

(defvar-local emacsvox-eat--completion-snapshot nil
  "Generation-scoped public screen state captured before terminal Tab input.")

(defvar-local emacsvox-eat--completion-timer nil
  "Timer that expires `emacsvox-eat--completion-snapshot'.")

(defvar-local emacsvox-eat--completion-serial 0
  "Monotonic identity for terminal completion transactions in this buffer.")

(defvar-local emacsvox-eat--screen-snapshot nil
  "Most recent public-API snapshot of the visible EAT screen.")

(defun emacsvox-eat--alternate-editing-p ()
  "Whether this session's Terminal profile follows alternate-screen edits."
  (and (eq emacsvox-eat-application-profile 'terminal)
       (emacsvox-eat--display-policy-p emacsvox-eat--alternate-screen-editing emacsvox-eat--screen-snapshot)
       (or (eq emacsvox-eat--alternate-screen-editing t)
           (plist-get (plist-get emacsvox-eat--screen-snapshot :activity) :field)
           (emacsvox-eat--shell-editing-row-p emacsvox-eat--screen-snapshot))))

(defvar-local emacsvox-eat--pending-screen-baseline nil
  "Screen snapshot at the beginning of the current update burst.")

(defvar-local emacsvox-eat--pending-screen-diff nil
  "Aggregate screen diff waiting for the terminal to become quiescent.")

(defvar-local emacsvox-eat--pending-alternate-screen-transitions nil
  "Alternate-screen states crossed during the pending update burst.")

(defvar-local emacsvox-eat--quiescence-timer nil
  "Timer waiting to finish the current EAT update burst.")

(defvar-local emacsvox-eat--pending-automatic-p nil
  "Non-nil when the whole pending burst permits automatic feedback.")

(defvar emacsvox-eat--automatic-feedback-allowed-p t
  "Dynamically bound eligibility of automatic feedback in a finished burst.")

(defvar-local emacsvox-eat--pending-follow-live-p nil
  "Non-nil when every update in the pending burst followed the live cursor.")

(defvar-local emacsvox-eat--update-serial 0
  "Monotonic serial number for observed EAT screen updates.")

(defvar-local emacsvox-eat--recent-input nil
  "Generation, last key, deadline, digest of earlier keys, key count and
number of characters seen from the group so far.")

(defvar-local emacsvox-eat--recent-navigation-intent nil
  "Content-free terminal navigation intent awaiting its first screen update.")

(defvar-local emacsvox-eat--pending-navigation-intent nil
  "Content-free terminal navigation intent for the current update burst.")

(defvar-local emacsvox-eat--input-row-offset nil
  "Character offset where editable input starts on its prompt row.")

(defvar-local emacsvox-eat--input-start-row nil
  "Screen row on which the current editable input starts.")

(defvar-local emacsvox-eat--input-row-anchor nil
  "Marker at the start of the prompt row on the scrolling main screen.")

(defvar-local emacsvox-eat--deletion-intent nil
  "Observed main-screen deletion awaiting its rendered terminal result.")

(defvar-local emacsvox-eat--deletion-timer nil
  "Timer that resolves an unobserved terminal deletion with a cue.")

(defvar-local emacsvox-eat--deletion-serial 0
  "Monotonic identity for terminal deletion transactions in this buffer.")

(defvar-local emacsvox-eat--secure-input-active-p nil
  "Non-nil while EAT is reading and sending protected terminal input.")

(defvar-local emacsvox-eat--last-screen-diff nil
  "Most recent quiesced screen diff retained for explicit review.")

(defvar-local emacsvox-eat--last-changed-screen nil
  "Screen snapshot belonging to `emacsvox-eat--last-screen-diff'.")

(defvar-local emacsvox-eat--last-likely-focus nil
  "Latest bounded terminal focus object retained for explicit review.")

(defvar-local emacsvox-eat--last-focus-presentation-identity nil
  "Identity of the most recently spoken terminal focus object.")

(defvar-local emacsvox-eat--pending-user-input-p nil
  "Non-nil when the current update burst followed terminal input.")

(defvar-local emacsvox-eat--quiescence-started-at nil
  "Time at which the current bounded EAT update burst began.")

(defvar-local emacsvox-eat--last-completion-output nil
  "Latest quiesced terminal candidate/help-row presentation.")

(defvar-local emacsvox-eat--background-output-timer nil
  "Timer waiting to finish one monitored background-output burst.")

(defvar-local emacsvox-eat--background-output-started-at nil
  "Time at which the pending monitored background-output burst began.")

(defvar-local emacsvox-eat--background-output-serial 0
  "Monotonic serial number for monitored background-output updates.")

(defvar-local emacsvox-eat--background-output-pending-p nil
  "Non-nil when a monitored background text change awaits quiescence.")

(defvar-local emacsvox-eat--review-buffer nil
  "Read-only buffer holding this terminal's explicitly frozen screen review.")

(defvar-local emacsvox-eat--terminal-id nil
  "Process-local integer used in replaceable EAT delivery keys.")

(defvar emacsvox-eat--next-terminal-id 0
  "Next process-local identifier for an initialized EAT buffer.")

(defconst emacsvox-eat--quiescence-delay 0.06
  "Seconds of quiet that finish one EAT screen update burst.")

(defconst emacsvox-eat--quiescence-maximum-delay 0.25
  "Maximum seconds a continuous EAT update burst may postpone classification.")

(defconst emacsvox-eat--completion-timeout 2.0
  "Seconds a terminal-side completion may await compatible remote output.")

(defconst emacsvox-eat--navigation-timeout 0.75
  "Seconds terminal navigation intent may be correlated with screen changes.")

(defconst emacsvox-eat--deletion-timeout 0.75
  "Seconds a visible terminal deletion may await a rendered result.")

(defconst emacsvox-eat--maximum-spoken-candidates 8
  "Maximum inferred terminal candidates spoken automatically at once.")

(defconst emacsvox-eat--maximum-deletion-characters 32
  "Maximum characters spoken from one observed deletion burst.")

(defconst emacsvox-eat--maximum-review-lines 40
  "Maximum retained terminal rows spoken by one explicit review command.")

(defconst emacsvox-eat--maximum-review-characters 4000
  "Maximum retained terminal characters spoken by one review command.")

(defun emacsvox-eat--remember-input-row-offset (&optional snapshot)
  "Remember the input start at the cursor in the editable SNAPSHOT.
Do nothing when an input start is already known for the current prompt."
  (setq snapshot (or snapshot emacsvox-eat--screen-snapshot))
  ;; Interrupts can start a new prompt without sending Return.  Reuse
  ;; the previous boundary only while its row is part of this input.
  (when-let* ((row emacsvox-eat--input-start-row)
              (cursor-row (plist-get snapshot :cursor-row))
              ((< row cursor-row))
              (first (emacsvox-eat--wrapped-row-limit snapshot))
              ((< row first)))
    (setq emacsvox-eat--input-start-row nil
          emacsvox-eat--input-row-offset nil
          emacsvox-eat--input-row-anchor nil))
  (unless emacsvox-eat--input-row-offset
    (let* ((text (plist-get snapshot :text))
           (offset (plist-get snapshot :cursor-offset))
           (row (plist-get snapshot :cursor-row)))
      (when (and text
                 (integerp offset)
                 (integerp row)
                 (or (not (plist-get snapshot :alternate-screen))
                     (emacsvox-eat--alternate-editing-p)))
        (let ((starts (emacsvox-eat--row-start-offsets text)))
          (when (< -1 row (length starts))
            (setq emacsvox-eat--input-row-offset
                  (+ (- offset (aref starts row))
                     (if (plist-get snapshot :cursor-past-margin) 1 0))
                  emacsvox-eat--input-start-row row
                  emacsvox-eat--input-row-anchor
                  (when-let* (((not (plist-get snapshot :alternate-screen)))
                              (beginning (plist-get snapshot :display-beginning)))
                    (save-excursion
                      (goto-char beginning)
                      (forward-line row)
                      (point-marker)))))))))
  emacsvox-eat--input-row-offset)

(defun emacsvox-eat--cancel-quiescence ()
  "Cancel and clear the pending EAT quiescence transaction."
  (when (timerp emacsvox-eat--quiescence-timer)
    (cancel-timer emacsvox-eat--quiescence-timer))
  (emacsvox-eat--clear-collected-output)
  (setq emacsvox-eat--quiescence-timer nil
        emacsvox-eat--pending-screen-baseline nil
        emacsvox-eat--pending-screen-diff nil
        emacsvox-eat--pending-alternate-screen-transitions nil
        emacsvox-eat--pending-window-origin nil
        emacsvox-eat--pending-profile-origin nil
        emacsvox-eat--pending-follow-live-p nil
        emacsvox-eat--pending-automatic-p nil
        emacsvox-eat--pending-user-input-p nil
        emacsvox-eat--pending-navigation-intent nil
        emacsvox-eat--quiescence-started-at nil))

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

(defun emacsvox-eat--retain-screen-change (diff snapshot)
  "Retain terminal DIFF ending at SNAPSHOT for explicit review."
  (setq emacsvox-eat--last-screen-diff diff
        emacsvox-eat--last-changed-screen snapshot)
  (if-let* ((focus (plist-get diff :likely-focus)))
      (progn
        (unless
            (equal
             (plist-get focus :identity)
             emacsvox-eat--last-focus-presentation-identity)
          (setq emacsvox-eat--last-focus-presentation-identity nil))
        (setq emacsvox-eat--last-likely-focus focus))
    (when (or (plist-get diff :text-changed)
              (plist-get diff :style-changed)
              (plist-get diff :cursor-moved)
              (plist-get diff :size-changed)
              (plist-get diff :alternate-screen-changed)
              (plist-get diff :generation-changed))
      (setq emacsvox-eat--last-likely-focus nil
            emacsvox-eat--last-focus-presentation-identity nil)))
  (emacsvox-eat--retain-metadata-change diff snapshot)
  (cond
   ((eq emacsvox-eat-application-profile 'vim) nil)
   ((plist-get diff :prompt-status-changed)
    (setq emacsvox-eat--last-status-text
          (emacsvox-eat--prompt-status-text
           (plist-get diff :new-prompt-status))))
   (t
    (when-let* ((status (emacsvox-eat--retained-status-row diff snapshot)))
      (setq emacsvox-eat--last-status-text status)))))

(defun emacsvox-eat--prefer-opening-result-p (states diff snapshot)
  "Let an opening result in DIFF and SNAPSHOT explain a single entry in STATES.
If a direct application is still drawing, its existing action owns the
orientation cue until confirmation, cancellation or the original timeout."
  (when (and (equal states '(t)) (not (eq emacsvox-eat-verbosity 'terse)))
    (let* ((page (plist-get emacsvox-eat--alternate-submission :pager-action))
           (action emacsvox-eat--activity-action)
           (direct (plist-get (plist-get action :before) :direct)))
      (cond
       ((and (plist-get diff :less-page) (plist-get (plist-get snapshot :pager) :direct)) t)
       ((and (plist-get page :filename) (plist-get (plist-get page :area) :direct))
        (setf (plist-get page :entry) t))
       ((and direct
             (or (eq (plist-get action :operation) 'open)
                 (and (eq (plist-get action :operation) 'launch)
                      (string-blank-p (or (plist-get snapshot :text) "")))))
        (setf (plist-get action :entry) t))))))

(defun emacsvox-eat--unconfirmed-entry (action)
  "Announce the screen once if ACTION expires before a confirmed result."
  (when (and (plist-get action :entry)
             (eq emacsvox-eat-application-profile 'terminal)
             (not emacsvox-eat--secure-input-active-p) (not emacsvox-eat--interaction-interrupted)
             (plist-get emacsvox-eat--screen-snapshot :alternate-screen)
             (emacsvox-eat--automatic-eligible-p))
    (emacsvox-eat--present-alternate-screen-transitions '(t))))

(defun emacsvox-eat--screen-quiesced (diff snapshot)
  "Retain and present the selected terminal DIFF ending at SNAPSHOT."
  (prog1
      (cond
       ((when-let* ((states
                     (emacsvox-eat--alternate-screen-transitions
                      diff snapshot)))
          (emacsvox-eat--cancel-completion)
          (emacsvox-eat--cancel-deletion)
          (setq emacsvox-eat--recent-input nil
                emacsvox-eat--last-status-text nil
                emacsvox-eat--last-status-spoken-at 0.0
                emacsvox-eat--last-completion-output nil
                emacsvox-eat--last-likely-focus nil
                emacsvox-eat--last-focus-presentation-identity nil)
          (emacsvox-eat--retain-screen-change diff snapshot)
          (when (and emacsvox-eat-autospeak (not emacsvox-eat--interaction-interrupted)
                     emacsvox-eat--automatic-feedback-allowed-p
                     (not (emacsvox-eat--prefer-opening-result-p states diff snapshot)))
            (emacsvox-eat--diagnose-output 'presentation-selected 'screen-transition)
            (if-let* ((exit (plist-get diff :mux-exit)))
                (emacsvox-eat--submit
                 (car exit) (emacsvox-eat--facts 'command-interaction 'operation-completed)
                 'state-change (cadr exit))
              (emacsvox-eat--present-alternate-screen-transitions states)))
          t))
       ((or (plist-get snapshot :activity) (plist-get snapshot :activity-exit)
            (plist-get diff :less-page) (plist-get diff :page-incomplete))
        (emacsvox-eat--retain-screen-change diff snapshot))
       ((when-let* ((deletion (plist-get diff :deletion)))
          (emacsvox-eat--present-observed-deletion deletion snapshot))
        (emacsvox-eat--diagnose-output 'presentation-selected 'deletion)
        (emacsvox-eat--retain-screen-change diff snapshot))
       ((when-let* ((completion
                     (emacsvox-eat--pending-inline-completion snapshot)))
          (emacsvox-eat--retain-screen-change
           (plist-get completion :diff) snapshot)
          (emacsvox-eat--cancel-completion)
          (setq emacsvox-eat--last-completion-output nil)
          (emacsvox-eat--diagnose-output 'presentation-selected 'completion)
          (emacsvox-eat--present-inline-completion
           (plist-get completion :text))
          t))
       ((when-let* ((completion
                     (emacsvox-eat--pending-completion-output snapshot)))
          (setq completion
                (plist-put
                 completion :repeated
                 (emacsvox-eat--completion-repeated-p completion)))
          (emacsvox-eat--retain-screen-change
           (plist-get completion :diff) snapshot)
          (emacsvox-eat--cancel-completion)
          (setq emacsvox-eat--last-completion-output completion)
          (emacsvox-eat--diagnose-output 'presentation-selected 'completion)
          (emacsvox-eat--present-completion-output completion)
          t))
       ;; A question or status can include text drawn while away. Use only
       ;; the collected continuation until the program replaces that row.
       ((when-let* (((not (or emacsvox-eat--paste-echo emacsvox-eat--paste-ended-at)))
                    (question (or (emacsvox-eat--question-menu-feedback diff snapshot)
                                  (and (not emacsvox-eat--interrupted-row)
                                       (or (emacsvox-eat--question-input-feedback diff snapshot)
                                           (emacsvox-eat--alternate-question
                                            (emacsvox-eat--dialogue-shell-view snapshot)))))))
          (emacsvox-eat--retain-screen-change diff snapshot)
          (when (and emacsvox-eat-autospeak
                     emacsvox-eat--automatic-feedback-allowed-p)
            (if (eq question 'earlier-menu)
                (emacsvox-eat--diagnose-output 'retained 'automatic-feedback-boundary)
              (emacsvox-eat--diagnose-output 'presentation-selected 'question)
              (emacsvox-eat--submit
               question (emacsvox-eat--facts
                         'command-output 'focus-entered 'output-navigation)
               'navigation (and (plist-get snapshot :alternate-screen) 'ask-question) 'replaceable
               (emacsvox-eat--terminal-delivery-key 'focus))))
          t))
       ((when-let* ((focus (plist-get diff :likely-focus)))
          (emacsvox-eat--retain-screen-change diff snapshot)
          (emacsvox-eat--present-likely-focus focus)
          t))
       ((emacsvox-eat--present-arrow-scroll diff snapshot)
        (emacsvox-eat--diagnose-output
         'presentation-selected (if (plist-get diff :pager-line) 'pager-line 'scroll))
        (emacsvox-eat--retain-screen-change diff snapshot))
       ((emacsvox-eat--main-screen-navigation-text diff snapshot)
        (emacsvox-eat--retain-screen-change diff snapshot)
        (emacsvox-eat--present-main-screen-navigation diff snapshot)
        t)
       ((emacsvox-eat--completion-current-p)
        ;; Candidate/help output can pause on a completed row before the peer
        ;; redraws its input.  Retain that partial screen without letting the
        ;; ordinary output path announce it and then repeat it at completion.
        (emacsvox-eat--retain-screen-change diff snapshot)
        (emacsvox-eat--diagnose-output 'retained 'completion-pending))
       (t
        (emacsvox-eat--retain-screen-change diff snapshot)
        (cond
         ((not emacsvox-eat-autospeak)
          (emacsvox-eat--diagnose-output 'retained 'autospeak-off))
         ((not emacsvox-eat--automatic-feedback-allowed-p)
          (emacsvox-eat--diagnose-output 'retained 'burst-ineligible))
         ((eq emacsvox-eat-verbosity 'terse)
          (emacsvox-eat--diagnose-output 'retained 'terse)))
        (when (and emacsvox-eat-autospeak
                   emacsvox-eat--automatic-feedback-allowed-p
                   (not (eq emacsvox-eat-verbosity 'terse)))
          (cond
           ((and (plist-get diff :unfinished-output-only)
                 (not emacsvox-eat--interrupted-row)
                 (not (plist-get diff :prompt-output))
                 (emacsvox-eat--status-row diff snapshot))
            (emacsvox-eat--diagnose-output 'presentation-selected 'status)
            (emacsvox-eat--present-status (emacsvox-eat--status-row diff snapshot)))
           ((plist-get diff :collected-output)
            (emacsvox-eat--diagnose-output 'presentation-selected 'collected-output)
            (emacsvox-eat--present-command-output
             (plist-get diff :collected-output) (plist-get diff :running-output)))
           ((and (not (plist-get diff :output-observed))
                 (emacsvox-eat--complete-output-rows diff snapshot))
            (emacsvox-eat--diagnose-output 'presentation-selected 'screen-output)
            (let ((rows (emacsvox-eat--complete-output-rows diff snapshot)))
              (emacsvox-eat--present-output-rows rows)))
           (t
            (if-let* (((not emacsvox-eat--interrupted-row))
                      ((not (plist-get diff :prompt-output)))
                      (status (emacsvox-eat--status-row diff snapshot)))
                (progn
                  (emacsvox-eat--diagnose-output 'presentation-selected 'status)
                  (emacsvox-eat--present-status status))
              (emacsvox-eat--diagnose-output 'retained 'no-ordinary-output)))))))
    (when (and emacsvox-eat-autospeak emacsvox-eat--automatic-feedback-allowed-p)
      (when-let* ((activity (plist-get snapshot :activity))
                  (text (emacsvox-eat--activity-result activity)))
        (emacsvox-eat--diagnose-output
         'presentation-selected
         (pcase (plist-get activity :kind)
           ('dialogue 'dialogue-control)
           ('patch 'staging-question)
           ('mixer 'mixer-control)
           ('finder 'finder-choice)))
        (if (plist-get diff :alternate-screen-changed)
            (emacsvox-eat--submit text (emacsvox-eat--facts 'command-output 'command-output-received)
                      'continuous)
          (emacsvox-eat--submit text (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation)
                    'navigation nil 'replaceable (emacsvox-eat--terminal-delivery-key 'focus))))
      (when-let* ((text (plist-get diff :activity-output)))
        (emacsvox-eat--diagnose-output 'presentation-selected 'collected-output)
        (emacsvox-eat--submit text (emacsvox-eat--facts 'command-output 'command-output-received) 'continuous))
      (when-let* ((page (plist-get diff :less-page))
                  ((not (eq emacsvox-eat-verbosity 'terse))))
        (emacsvox-eat--diagnose-output 'presentation-selected 'pager-page)
        ;; The opening page provides orientation. A later page replaces
        ;; the one the reader has left.
        (let ((text (mapconcat (lambda (row)
                                 (emacsvox-eat--speech-row
                                  (emacsvox-eat--sanitize-output-row row)))
                               page "\n")))
          (if (plist-get diff :alternate-screen-changed)
              (emacsvox-eat--submit
               text (emacsvox-eat--facts 'command-output 'command-output-received)
               'continuous)
            (emacsvox-eat--submit
             text (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation)
             'navigation nil 'replaceable (emacsvox-eat--terminal-delivery-key 'focus)))))
      (emacsvox-eat--present-metadata-change diff snapshot)
      (emacsvox-eat--present-prompt-status diff))))

(defun emacsvox-eat--mux-feedback (origin view outer unchanged request)
  "Present a response to REQUEST in the window path that owns it.
ORIGIN is the complete path.  Localise VIEW and OUTER for a nested
reader, then identify the program on entry and numbered window
changes.  UNCHANGED distinguishes a request from a visible result."
  (let* ((visible (plist-get view :mux-control))
         (parents (plist-get (or request visible) :parents))
         (control (and (equal parents (plist-get visible :parents)) visible))
         (raw (and parents (emacsvox-eat--mux-inside (or outer view) parents)))
         (path (if raw (nthcdr (length parents) origin) origin))
         (local (cond
                 ;; An outer command may leave a question open inside
                 ;; its pane.  Only the enclosing layout can answer it.
                 ((and visible (not control))
                  (emacsvox-eat--active-screen
                   (plist-put (copy-sequence (or raw outer)) :mux-control nil)))
                 ((and raw (not control))
                  (let ((active (emacsvox-eat--active-screen raw)))
                    (if-let* ((notice (plist-get view :screen-notice)))
                        (plist-put active :screen-notice notice)
                      active)))
                 (t view)))
         (feedback (funcall (if (eq (caaar path) 'screen)
                                #'emacsvox-eat--gnu-screen-feedback
                              #'emacsvox-eat--tmux-feedback)
                            path local (or raw outer) unchanged (and (or raw (not parents)) request)))
         (text (cadr feedback))
         (prior (plist-get request :control))
         (window (eq (nth 3 feedback) 'window))
         (entry (and raw control (not (and prior (eq (plist-get control :kind) 'notice)))
                     (not (eq (plist-get control :kind) (plist-get prior :kind)))
                     (not (eq (plist-get control :kind) (plist-get prior :parent)))))
         (name (if (or (eq (car feedback) 'screen-position)
                       (and (not window) (eq (caaar path) 'screen))) "Screen" "tmux")))
    (if (and (stringp text)
             (or entry (and window (or (cdr origin) (cdr (emacsvox-eat--window-locations view outer)))))
             (not (string-prefix-p name text)))
        (cons (car feedback) (cons (concat name ". " text) (cddr feedback)))
      feedback)))

(defun emacsvox-eat--position-text (change previous screen)
  "Add a reader change since PREVIOUS to the position in CHANGE on SCREEN.
Keep titles intact.  Avoid repeating a title that already names the reader."
  (let* ((text (cadr change))
         (label (when (and previous (not (eq previous emacsvox-eat-application-profile))
                           (memq (car change) '(tmux-position screen-position)))
                  (cond ((eq emacsvox-eat-application-profile 'vim) "Vim")
                        ((or (emacsvox-eat--alternate-prompt screen)
                             (emacsvox-eat--shell-editing-row-p screen)) "Shell")))))
    (if (and label (not (member (downcase label) (split-string (downcase text) ", "))))
        (concat text ", " label)
      text)))

(defun emacsvox-eat--finish-quiescence
    (buffer generation serial &optional terminal-exiting-p)
  "Finish BUFFER's update burst identified by GENERATION and SERIAL.
When TERMINAL-EXITING-P is non-nil, use the live-follow state recorded while
the terminal still existed instead of consulting its deleted cursor."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-eat--quiescence-timer
                 (= generation emacsvox-eat--generation)
                 (= serial emacsvox-eat--update-serial))
        (setq emacsvox-eat--quiescence-timer nil)
        (emacsvox-eat--check-rendered-output)
        (let* ((completed-output-lines emacsvox-eat--collected-output-lines)
               ;; A question or prompt at the cursor keeps its explanation.
               (latest (and (eq emacsvox-eat-running-output 'latest)
                            (not (or emacsvox-eat--unfinished-output emacsvox-eat--pending-prompt))
                            (emacsvox-eat--finish-output-row emacsvox-eat--latest-output-row)))
               (prompt-output-p (not (null emacsvox-eat--prompt-ranges)))
               (question (and emacsvox-eat--unfinished-output
                              (not emacsvox-eat--interrupted-row)
                              (emacsvox-eat--question-at-cursor emacsvox-eat--screen-snapshot)
                              (car emacsvox-eat--unfinished-output)))
               (_ (emacsvox-eat--collect-unfinished-output question))
               (prompt emacsvox-eat--pending-prompt)
              (baseline emacsvox-eat--pending-screen-baseline)
              (diff emacsvox-eat--pending-screen-diff)
              (snapshot emacsvox-eat--screen-snapshot)
              (window-origin emacsvox-eat--pending-window-origin)
              (profile-origin emacsvox-eat--pending-profile-origin)
              (mux-request (emacsvox-eat--mux-current-request))
              (collected-output (or latest (emacsvox-eat--collected-output-text question)))
              (output-observed emacsvox-eat--output-observed-p)
              (navigation emacsvox-eat--pending-navigation-intent)
              (deletion emacsvox-eat--deletion-intent)
              (alternate-screen-transitions
               (nreverse emacsvox-eat--pending-alternate-screen-transitions))
              (emacsvox-eat--automatic-feedback-allowed-p
               emacsvox-eat--pending-automatic-p)
              (followed-live-p emacsvox-eat--pending-follow-live-p)
              (user-input-p emacsvox-eat--pending-user-input-p))
          (setq emacsvox-eat--pending-prompt nil
                emacsvox-eat--pending-screen-baseline nil
                emacsvox-eat--pending-screen-diff nil
                emacsvox-eat--pending-alternate-screen-transitions nil
                emacsvox-eat--pending-window-origin nil
                emacsvox-eat--pending-profile-origin nil
                emacsvox-eat--mux-request nil
                emacsvox-eat--pending-follow-live-p nil
                emacsvox-eat--pending-automatic-p nil
                emacsvox-eat--pending-user-input-p nil
                emacsvox-eat--pending-navigation-intent nil
                emacsvox-eat--quiescence-started-at nil)
          (emacsvox-eat--clear-collected-output)
          (when (and diff (not emacsvox-eat--interpretation-paused)
                     (emacsvox-eat--foreground-p))
            (setq diff (plist-put diff :user-input (not (null user-input-p))))
            (when prompt-output-p
              (setq diff (plist-put diff :prompt-output t)))
            (when (and output-observed (zerop completed-output-lines))
              (setq diff (plist-put diff :unfinished-output-only t)))
            (when output-observed
              (setq diff (plist-put diff :output-observed t)))
            (when collected-output
              (setq diff (plist-put diff :collected-output collected-output))
              (when latest (setq diff (plist-put diff :running-output t))))
            (when alternate-screen-transitions
              (setq diff
                    (plist-put
                     diff :alternate-screen-transitions
                     alternate-screen-transitions)))
            (when-let* ((mux-request) (emacsvox-eat--alternate-screen-output)
                        ((or (equal alternate-screen-transitions '(nil))
                             (and (equal alternate-screen-transitions '(nil t))
                                  (eq (plist-get mux-request :command) 'lock))))
                        (exit (if (eq (plist-get mux-request :tool) 'screen)
                                  (emacsvox-eat--gnu-screen-exit snapshot mux-request)
                                (emacsvox-eat--tmux-exit snapshot mux-request))))
              (setq diff (plist-put diff :mux-exit exit)))
            (when (and (emacsvox-eat--navigation-intent-current-p navigation)
                       (not (plist-get navigation :ambiguous)))
              (when (and (emacsvox-eat--alternate-editing-p)
                         (emacsvox-eat--status-refresh-p baseline snapshot 'allow-motion))
                (setq diff (plist-put diff :status-refresh t)))
              (when-let* ((start (emacsvox-eat--alternate-history-start baseline snapshot navigation)))
                (setq diff (plist-put diff :history-start start)))
              (when-let* ((focus
                           (emacsvox-eat--likely-focus-change
                            baseline snapshot diff navigation)))
                (setq diff (plist-put diff :likely-focus focus)))
              (setq diff (plist-put diff :navigation navigation)))
            (when (and (emacsvox-eat--deletion-intent-current-p deletion)
                       (plist-get deletion :transported)
                       (not (emacsvox-eat--status-refresh-p (plist-get deletion :screen) snapshot)))
              (setq diff (plist-put diff :deletion deletion)))
            (let ((live (if terminal-exiting-p followed-live-p (emacsvox-eat--following-live-p))))
              (cond
               ((and live window-origin (not terminal-exiting-p) (not alternate-screen-transitions))
                ;; Only orient the listener.  A redraw of the destination
                ;; cannot be a reply from the shell or editor we left.
                (when-let* ((emacsvox-eat-autospeak) (emacsvox-eat--automatic-feedback-allowed-p)
                            (emacsvox-eat--alternate-screen-output)
                            (change (emacsvox-eat--mux-feedback
                                     window-origin snapshot emacsvox-eat--outer-screen
                                     (plist-get diff :unchanged) mux-request)))
                  (emacsvox-eat--diagnose-output 'presentation-selected (car change))
                  (pcase (car change)
                    ('tmux-request
                     (setq emacsvox-eat--mux-request
                           (emacsvox-eat--tmux-opening-hint mux-request
                                                            (caar (plist-get mux-request :origin)))))
                    ('screen-request
                     (setq emacsvox-eat--mux-request
                           (emacsvox-eat--gnu-screen-opening-hint mux-request))))
                  (if (characterp (cadr change))
                      (progn
                        (when (nth 2 change) (emacsvox-icon (nth 2 change)))
                        (emacsvox-speak-this-char (cadr change)))
                    (emacsvox-eat--submit
                     (emacsvox-eat--position-text change profile-origin snapshot)
                     (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation)
                     'navigation (nth 2 change) 'replaceable (emacsvox-eat--terminal-delivery-key 'focus)))))
               ((and live (eq profile-origin 'terminal) (eq emacsvox-eat-application-profile 'vim)
                     (not emacsvox-eat--vim-keys))
                (emacsvox-eat--retain-screen-change diff snapshot)
                (when (and emacsvox-eat-autospeak emacsvox-eat--automatic-feedback-allowed-p
                           (not emacsvox-eat--interaction-interrupted))
                  (let ((question (emacsvox-eat--vim-entry-prompt snapshot)))
                    (when question (setq emacsvox-eat--last-status-text question))
                    (emacsvox-eat--diagnose-output 'presentation-selected 'editor)
                    (emacsvox-eat--submit
                     (if question (concat "Vim. " question) "Vim")
                     (emacsvox-eat--facts 'command-interaction 'state-changed)
                     'state-change (if question 'ask-short-question 'open-object)))))
               ((and (eq emacsvox-eat-application-profile 'vim)
                     (or profile-origin (null alternate-screen-transitions) (not (plist-get snapshot :alternate-screen))
                         (emacsvox-eat--vim-resuming-p)))
                (unless live (emacsvox-eat--vim-reset))
                (emacsvox-eat--retain-screen-change diff snapshot)
                (cond
                 ((or emacsvox-eat--vim-suspended emacsvox-eat--interaction-interrupted))
                 ((and live (emacsvox-eat--vim-shell-return-p snapshot prompt emacsvox-eat--profile-caller))
                  (emacsvox-eat--leave-application)
                  (when (or user-input-p (and emacsvox-eat-autospeak
                                              emacsvox-eat--automatic-feedback-allowed-p))
                    (emacsvox-eat--submit "Terminal profile"
                                          (emacsvox-eat--facts 'command-interaction 'state-changed)
                                          'state-change))
                  (when (and prompt emacsvox-eat-autospeak emacsvox-eat--automatic-feedback-allowed-p)
                    (emacsvox-eat--present-ready-prompt prompt)))
                 (t
                  (emacsvox-eat--vim-settled
                   baseline snapshot diff
                   (and live emacsvox-eat-autospeak emacsvox-eat--automatic-feedback-allowed-p)))))
               (live
                (when (or (plist-get snapshot :activity) (plist-get snapshot :activity-exit))
                  (setq prompt nil)
                  (when-let* ((emacsvox-eat--automatic-feedback-allowed-p) (emacsvox-eat-autospeak)
                              ((plist-get snapshot :activity-exit))
                              (reply (emacsvox-eat--finish-activity-return snapshot)))
                    (setq prompt (plist-get reply :prompt)
                          diff (plist-put diff :activity-output (plist-get reply :output)))))
                (when (and emacsvox-eat--automatic-feedback-allowed-p emacsvox-eat-autospeak)
                  (if-let* ((result (emacsvox-eat--pager-result
                                     (plist-get emacsvox-eat--alternate-submission :pager-action)
                                     emacsvox-eat--alternate-submission snapshot (float-time))))
                      (progn
                        (emacsvox-eat--cancel-submission)
                        (setq snapshot (plist-put snapshot :pager (car result))
                              emacsvox-eat--screen-snapshot snapshot
                              diff (append (cdr result) diff)))
                    (when-let* ((reply (emacsvox-eat--alternate-reply
                                        (emacsvox-eat--dialogue-shell-view snapshot))))
                      (setq prompt (or prompt (car reply)))
                      (when-let* ((output (emacsvox-eat--command-output (cdr reply) (not prompt))))
                        (setq diff (plist-put diff :collected-output output))
                        (unless prompt (setq diff (plist-put diff :running-output t)))))))
                (when-let* ((action (plist-get emacsvox-eat--alternate-submission :pager-action))
                            ((not (plist-get action :direction)))
                            ((plist-get snapshot :alternate-screen)))
                  (setq diff (plist-put diff :page-incomplete t)))
                (emacsvox-eat--screen-quiesced diff snapshot)
                (when (and prompt emacsvox-eat-autospeak emacsvox-eat--automatic-feedback-allowed-p)
                  (emacsvox-eat--present-ready-prompt prompt)))
               (t
                (emacsvox-eat--retain-screen-change diff snapshot)
                (emacsvox-eat--diagnose-output 'retained 'reviewing-scrollback))))))))))

(defun emacsvox-eat--flush-quiescence-before-exit ()
  "Finish eligible foreground output before EAT deletes its process state."
  (when emacsvox-eat--quiescence-timer
    (when (timerp emacsvox-eat--quiescence-timer)
      (cancel-timer emacsvox-eat--quiescence-timer))
    (emacsvox-eat--finish-quiescence
     (current-buffer) emacsvox-eat--generation
     emacsvox-eat--update-serial 'terminal-exiting)))

(defun emacsvox-eat--schedule-quiescence ()
  "Restart the timer for the current selected EAT update burst."
  (when (timerp emacsvox-eat--quiescence-timer)
    (cancel-timer emacsvox-eat--quiescence-timer))
  (let* ((elapsed
          (max 0.0
               (- (float-time)
                  (or emacsvox-eat--quiescence-started-at (float-time)))))
         (deadline-delay
          (max 0.0 (- emacsvox-eat--quiescence-maximum-delay elapsed)))
         (delay (or (and emacsvox-eat--alternate-submission
                         (emacsvox-eat--running-delay
                          (emacsvox-eat--dialogue-shell-view emacsvox-eat--screen-snapshot)
                          deadline-delay))
                    (min emacsvox-eat--quiescence-delay deadline-delay)))
         (wait-until (plist-get emacsvox-eat--mux-request :wait-until)))
    ;; Wait for the multiplexer only while its reply is missing.
    (when (and wait-until emacsvox-eat--pending-window-origin
               (null emacsvox-eat--pending-alternate-screen-transitions)
               (or (equal emacsvox-eat--update-serial (plist-get emacsvox-eat--mux-request :serial))
                   (and (memq (plist-get emacsvox-eat--mux-request :key) '(escape 27))
                        (not (plist-get emacsvox-eat--screen-snapshot :mux-control)))))
      (setq delay (max delay (- wait-until (float-time)))))
    (setq emacsvox-eat--quiescence-timer
          (run-at-time
           delay nil #'emacsvox-eat--finish-quiescence
           (current-buffer) emacsvox-eat--generation
           emacsvox-eat--update-serial))))

(defun emacsvox-eat--discard-stale-focus ()
  "Forget focus if the screen changed without a foreground presentation."
  (when (and emacsvox-eat--last-likely-focus
             (cl-some (lambda (key)
                        (not (equal (plist-get emacsvox-eat--last-changed-screen key)
                                    (plist-get emacsvox-eat--screen-snapshot key))))
                      '(:cursor-offset :size :text :styles :display-beginning)))
    (setq emacsvox-eat--last-likely-focus nil
          emacsvox-eat--last-focus-presentation-identity nil)))

(defun emacsvox-eat--cancel-terminal-action ()
  "Forget local input awaiting a result, preserving independent output."
  (when (eq emacsvox-eat-application-profile 'vim) (emacsvox-eat--vim-forget-input))
  (emacsvox-eat--interrupt-activity-action)
  (emacsvox-eat--cancel-submission)
  (emacsvox-eat--cancel-completion)
  (emacsvox-eat--cancel-deletion)
  (setq emacsvox-eat--mux-prefix nil
        emacsvox-eat--recent-input nil
        emacsvox-eat--recent-navigation-intent nil
        emacsvox-eat--pending-navigation-intent nil))

(defun emacsvox-eat--interrupt-interaction ()
  "Discard the pending interaction on Stop or inspection.
An application can still be drawing its first screen.  Do not promote
that late change to an unsolicited announcement.  Independent streaming
output remains eligible."
  (setq emacsvox-eat--mux-request nil emacsvox-eat--mux-prefix nil)
  (when (or emacsvox-eat--alternate-submission emacsvox-eat--activity-action
            emacsvox-eat--vim-keys emacsvox-eat--completion-snapshot emacsvox-eat--deletion-intent
            emacsvox-eat--pending-user-input-p emacsvox-eat--recent-input
            emacsvox-eat--recent-navigation-intent emacsvox-eat--pending-alternate-screen-transitions
            emacsvox-eat--pending-window-origin)
    (setq emacsvox-eat--interaction-interrupted t)
    (emacsvox-eat--cancel-quiescence)
    (emacsvox-eat--discard-automatic-feedback)
    (emacsvox-eat--diagnose-output 'discarded 'interrupted))
  (emacsvox-eat--cancel-terminal-action))

(defun emacsvox-eat--before-command ()
  "Cancel pending feedback on an explicit Stop in this terminal.
Other commands can interrupt speech internally while sending a key."
  (when (eq this-command 'tts-stop)
    (emacsvox-eat--interrupt-interaction)))

(defun emacsvox-eat--mux-read-level (old before new request)
  "Let one reader check NEW against OLD and BEFORE following REQUEST.
All coordinates belong to the same multiplexer."
  (let ((prior (plist-get old :mux-control)))
    (if (eq (or (plist-get request :tool) (plist-get prior :tool)) 'screen)
        (emacsvox-eat--gnu-screen-view new before (or prior (plist-get request :control)) request)
      (emacsvox-eat--tmux-view old before new))))

(defun emacsvox-eat--mux-inner-view (old before new request parents)
  "Apply the ordinary reader inside PARENTS to OLD, BEFORE and NEW.
Keep the full display for explicit review.  Only a confirmed control
can replace NEW, including when REQUEST temporarily covers its bar."
  (let ((raw (or emacsvox-eat--outer-screen new)))
    (if-let* ((new) (before)
              ((equal (plist-get raw :size) (plist-get before :size)))
              ((equal (plist-get raw :generation) (plist-get before :generation)))
              (previous (emacsvox-eat--mux-inside before parents))
              (current (emacsvox-eat--mux-inside raw parents)))
        (let* ((prior (plist-get old :mux-control))
               (metadata (plist-get before :mux-control))
               (continued (equal parents (plist-get prior :parents)))
               (local-old (if continued old (emacsvox-eat--active-screen previous)))
               (local-before (if continued (plist-put previous :mux-control (plist-get metadata :local))
                               previous))
               (notice (emacsvox-eat--tmux-window-notice local-before current))
               local result)
          (let ((emacsvox-eat--outer-screen current))
            (setq result (emacsvox-eat--mux-read-level
                          local-old local-before (emacsvox-eat--active-screen current) request)
                  local (plist-get emacsvox-eat--outer-screen :mux-control)))
          (if-let* ((control
                     (or (plist-get result :mux-control)
                         (and notice (eq (plist-get request :tool) 'tmux)
                              (list :tool 'tmux :kind 'notice :notice notice :text (nth 2 notice)
                                    :window (nth 1 notice) :row (car notice)
                                    :origin (or (plist-get request :origin) (plist-get prior :origin)))))))
              (progn
                (setq emacsvox-eat--outer-screen
                      (plist-put raw :mux-control
                                 (list :tool (plist-get control :tool) :kind (plist-get control :kind)
                                       :parents parents
                                       :local (or local (list :row (car notice) :window (nth 1 notice))))))
                (plist-put (emacsvox-eat--unresolved-view raw 'multiplexer)
                           :mux-control (plist-put control :parents parents)))
            (if-let* ((status (plist-get result :screen-notice)))
                (plist-put new :screen-notice status)
              new)))
      ;; Losing the parent ends ownership even if the new pane has a
      ;; similar prompt. Never retry the inner request on the full screen.
      (setq emacsvox-eat--mux-request nil)
      new)))

(defun emacsvox-eat--mux-prompt-hint (control)
  "Keep just enough of CONTROL to recognise a prompt after an overlay.
Never retain the covered field, question text or application rows."
  (cond
   ((plist-get control :hint) control)
   ((or (plist-get control :field) (eq (plist-get control :kind) 'confirm))
    (append '(:hint t)
            (cl-loop for key in '(:tool :kind :target :parent :origin :parents :window :row :covered)
                     for value = (plist-get control key)
                     when value append (list key value))))))

(defun emacsvox-eat--mux-resume (view before covered)
  "Recheck COVERED in VIEW after an enclosing command or prompt.
BEFORE is the previous full display.  A redisplay may leave the inner
control in place.  A prompt that was hidden must be recognised anew."
  (let* ((control (plist-get view :mux-control))
         (raw (or emacsvox-eat--outer-screen view))
         (parents (plist-get covered :parents)))
    (cond
     (control
      (when-let* ((hint (emacsvox-eat--mux-prompt-hint covered)))
        (setq view (plist-put view :mux-control (plist-put control :covered hint))))
      view)
     ((or (not (plist-get raw :alternate-screen)) (plist-get view :tmux-notice)
          (plist-get view :screen-notice)
          (not (equal (plist-get before :generation) (plist-get raw :generation)))
          (not (equal (plist-get before :size) (plist-get raw :size)))) view)
     (t
      (let* ((emacsvox-eat--mux-request nil)
             (previous (if (plist-get covered :hint) raw before))
             (metadata (list :local (list :row (plist-get covered :row)
                                          :window (plist-get covered :window))))
             (outer emacsvox-eat--outer-screen)
             (candidate (emacsvox-eat--mux-inner-view
                         (list :mux-control covered)
                         (plist-put (copy-sequence previous) :mux-control metadata)
                         view nil parents)))
        (if (eq (plist-get (plist-get candidate :mux-control) :kind) (plist-get covered :kind))
            candidate
          (setq emacsvox-eat--outer-screen outer)
          view))))))

(defun emacsvox-eat--mux-view (old before new)
  "Check NEW for controls using OLD and the preceding full display BEFORE."
  (let* ((request (emacsvox-eat--mux-current-request))
         (prior (plist-get old :mux-control))
         (parents (plist-get (or request prior) :parents))
         (covered (if (< (length parents) (length (plist-get prior :parents)))
                      prior (plist-get prior :covered)))
         (view (if parents
                   (emacsvox-eat--mux-inner-view old before new request parents)
                 (emacsvox-eat--mux-read-level
                  (if (plist-get prior :parents) (emacsvox-eat--active-screen before) old)
                  before new request))))
    (if (and view covered) (emacsvox-eat--mux-resume view before covered) view)))

(defun emacsvox-eat--observe-pane-change (old before new)
  "Track zoom and report whether NEW left the pane in OLD and outer BEFORE.
A control can temporarily hide the application.  Compare its original
location with the destination once the control releases the display."
  (let* ((prior (plist-get old :mux-control))
         (from (or (emacsvox-eat--mux-path prior) (emacsvox-eat--window-locations old before)))
         (closing (and (eq (plist-get prior :tool) 'tmux)
                       (or (equal (plist-get prior :target) "pane") (eq (plist-get prior :kind) 'pane-menu))))
         (to (emacsvox-eat--window-locations new emacsvox-eat--outer-screen closing))
         (kind (car (emacsvox-eat--window-transition from to))))
    ;; A single command can both restore the split and select another
    ;; pane.  Compare the two unzoomed views before releasing an override.
    (pcase kind
      ('zoom (setq emacsvox-eat--unzoomed-location from))
      ('unzoom
       (setq kind (if emacsvox-eat--unzoomed-location
                      (car (emacsvox-eat--window-transition emacsvox-eat--unzoomed-location to))
                    (and (memq (plist-get (emacsvox-eat--mux-current-request) :command) '(cycle pane)) 'pane))
             emacsvox-eat--unzoomed-location nil)))
    (or (memq kind '(window pane split))
        (and closing (emacsvox-eat--tmux-pane-closed-p prior from (car to))))))

(defun emacsvox-eat--observe-screen ()
  "Capture and aggregate the current EAT screen without producing speech."
  ;; An echo split across updates can look like a progress indicator.
  ;; End the burst without retaining or classifying the protected row.
  (let* ((before emacsvox-eat--outer-screen)
         (snapshot emacsvox-eat--screen-snapshot)
         (pager (or (plist-get snapshot :pager)
                    (plist-get (plist-get emacsvox-eat--alternate-submission :pager-action) :area)))
         (new (if (eq emacsvox-eat--output-skip-row-p 'protected)
                  (progn (emacsvox-eat--cancel-quiescence) nil)
                (emacsvox-eat--mux-view
                 snapshot (or before snapshot)
                 (emacsvox-eat--capture-view t (plist-get pager :direct) (or before snapshot)))))
         (control (plist-get new :mux-control))
         ;; A single redraw can both uncover a caption and move the
         ;; application cursor. Validate the old window before comparing.
         (old (or (and new before (not control) (not emacsvox-eat--pending-window-origin)
                       (eq (plist-get (plist-get snapshot :mux-control) :kind) 'notice)
                       (emacsvox-eat--resume-notice-motion (plist-get snapshot :mux-control) before new))
                  snapshot))
         (prior (plist-get old :mux-control))
         (navigation (and new (emacsvox-eat--current-navigation-intent)))
         (window-changed (emacsvox-eat--window-changed-p old new))
         (profile-origin (or emacsvox-eat--pending-profile-origin emacsvox-eat-application-profile))
         origin)
    (when (and new (not (and (emacsvox-eat--inactive-refresh-p before old new)
                             (emacsvox-eat--automatic-eligible-p))))
      (when (and (or (plist-get new :screen-notice)
                     (and (or prior control) (not (equal prior control))
                          (or (not (eq (plist-get prior :kind) (plist-get control :kind)))
                              (emacsvox-eat--mux-current-request))))
                 (plist-get new :alternate-screen)
                 emacsvox-eat--alternate-screen-output
                 (not emacsvox-eat--interaction-interrupted)
                 (emacsvox-eat--automatic-eligible-p))
        ;; An empty Screen region already carries its new bounds. Keep
        ;; the starting rectangle until its removal or split settles.
        (setq origin (or emacsvox-eat--pending-window-origin (emacsvox-eat--mux-path (or prior control))
                         (emacsvox-eat--mux-path emacsvox-eat--mux-request))))
      ;; A failed move consumes the key without leaving the current pane.
      ;; Only repeat an identical notice in response to fresh input.
      (when (and (plist-get new :tmux-notice)
                 (or (not (equal (plist-get old :tmux-notice) (plist-get new :tmux-notice)))
                     (and emacsvox-eat--recent-input
                          (<= (float-time) (caddr emacsvox-eat--recent-input)))
                     (and (eq emacsvox-eat-application-profile 'vim) emacsvox-eat--vim-keys)))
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
                          (or (eq emacsvox-eat-application-profile 'vim)
                              (emacsvox-eat--window-locations new emacsvox-eat--outer-screen)))))
        (when (and emacsvox-eat--alternate-screen-output
                   (or emacsvox-eat--pending-window-origin (not emacsvox-eat--interaction-interrupted))
                   (equal (plist-get old :generation) (plist-get new :generation))
                   (emacsvox-eat--automatic-eligible-p))
          (setq origin (or origin emacsvox-eat--pending-window-origin
                           (emacsvox-eat--window-locations old before))))
        ;; Screen restores a covered caption on C-a itself.  Keep that
        ;; prefix only if the original window still has the focus.
        (let ((prefix emacsvox-eat--mux-prefix))
          (emacsvox-eat--cancel-terminal-action)
          (when (and prefix (eq (plist-get prior :kind) 'notice)
                     (emacsvox-eat--mux-prefix-current-p
                      prefix emacsvox-eat--generation (emacsvox-eat--window-locations new emacsvox-eat--outer-screen)))
            (setq emacsvox-eat--mux-prefix prefix)))
        (emacsvox-eat--cancel-quiescence)
        (cond
         ((and (not control) (emacsvox-eat--observe-pane-change old before new))
          (emacsvox-eat--leave-application))
         ((eq emacsvox-eat-application-profile 'vim)
          (emacsvox-eat--vim-reset)
          (setq emacsvox-eat--vim-suspended t)))
        (emacsvox-eat--diagnose-output 'discarded 'window-changed)
        (setq old nil navigation nil
              window-changed nil
              emacsvox-eat--pending-prompt nil
              emacsvox-eat--input-start-row nil
              emacsvox-eat--input-row-offset nil
              emacsvox-eat--input-row-anchor nil
              emacsvox-eat--last-screen-diff nil
              emacsvox-eat--last-changed-screen nil
              emacsvox-eat--last-likely-focus nil
              emacsvox-eat--last-focus-presentation-identity nil
              emacsvox-eat--last-completion-output nil
              emacsvox-eat--last-status-text nil))
      (when (and emacsvox-eat--vim-suspended (not control)
                 (or prior
                     ;; Leaving the pane already released a manual choice.
                     ;; Zooming it can expose an editor with no ruler.
                     (and (eq emacsvox-eat--profile-choice 'vim)
                          (emacsvox-eat--window-locations new emacsvox-eat--outer-screen))
                     (emacsvox-eat--vim-visible-p new)))
        ;; Start with this window's own baseline.  A mode change in a
        ;; different window does not answer the key that changed windows.
        (setq origin (or origin emacsvox-eat--pending-window-origin))
        (emacsvox-eat--cancel-quiescence)
        (setq emacsvox-eat--vim-suspended nil old nil))
      ;; Start a fresh burst from the destination.  Keep only the origin's
      ;; geometry and window identity across a multi-step redraw.
      (when origin
        (setq emacsvox-eat--pending-window-origin origin old new))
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
                 (not (and (eq emacsvox-eat-application-profile 'vim)
                           emacsvox-eat--vim-shell-command-until
                           (<= (float-time) emacsvox-eat--vim-shell-command-until))))
        (emacsvox-eat--leave-application)
        (setq navigation nil))
      (when (and (eq emacsvox-eat-application-profile 'vim)
                 (not (and (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p))))
        (emacsvox-eat--vim-reset))
      (if (not (emacsvox-eat--automatic-eligible-p))
          (emacsvox-eat--discard-automatic-feedback)
        ;; A fresh update can beat the timer for a discarded burst. Start
        ;; from the last screen without clearing newly collected replies.
        (when (and emacsvox-eat--pending-screen-baseline
                   (not emacsvox-eat--pending-automatic-p))
          (setq emacsvox-eat--pending-screen-baseline nil
                emacsvox-eat--pending-alternate-screen-transitions nil
                emacsvox-eat--pending-user-input-p nil)))
      (when (or (plist-get old :pager) (plist-get old :pager-resize))
        (if-let* ((area (emacsvox-eat--continuing-pager
                         old new (plist-get emacsvox-eat--alternate-submission :pager-action))))
            (progn
              (setq new (plist-put new :pager area))
              ;; A notice answers this key without moving the document.
              (when (plist-get area :notice) (emacsvox-eat--cancel-submission)))
          (setq new (emacsvox-eat--resize-pager old new (float-time) emacsvox-eat--navigation-timeout))))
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
        (setq navigation nil
              emacsvox-eat--input-start-row nil
              emacsvox-eat--input-row-offset nil
              emacsvox-eat--input-row-anchor nil))
      ;; A status row or menu style can refresh before the application moves.
      ;; Reserve the arrow until that move or its original deadline.
      (if (or (and navigation
                   (or (memq (plist-get navigation :direction) '(up down))
                       (emacsvox-eat--alternate-editing-p))
                   (emacsvox-eat--status-refresh-p old new))
              (and (memq (plist-get navigation :direction) '(up down))
                   (emacsvox-eat--automatic-eligible-p)
                   (not (plist-get new :alternate-screen))
                   (equal (car (plist-get old :size)) (car (plist-get new :size)))
                   (equal (plist-get old :text) (plist-get new :text))
                   (emacsvox-eat--question-menu (plist-get new :rows)
                                                (plist-get new :cursor-row)
                                                (car (plist-get new :size)))))
          (setq navigation nil)
        (setq emacsvox-eat--recent-navigation-intent nil))
      (when (eq emacsvox-eat-application-profile 'terminal)
        (setq new (emacsvox-eat--observe-activity old new (emacsvox-eat--automatic-eligible-p)))
        (when-let* ((question (emacsvox-eat--continue-question old new)))
          (setq new (plist-put new :reply-question question)))
        (when (or (plist-get new :activity) (plist-get new :activity-exit))
          ;; Part-height applications draw in the main buffer. Never
          ;; treat a preview, list or query redraw as shell output.
          (emacsvox-eat--clear-collected-output)
          (setq navigation nil emacsvox-eat--pending-navigation-intent nil)
          (unless (plist-get old :activity)
            (emacsvox-eat--cancel-completion)
            (emacsvox-eat--cancel-deletion)
            (setq emacsvox-eat--recent-input nil)))
        (emacsvox-eat--follow-application old new)
        (when (eq emacsvox-eat-application-profile 'vim) (setq navigation nil)))
      (when (and (not (eq profile-origin emacsvox-eat-application-profile))
                 (or (eq emacsvox-eat-application-profile 'vim) origin)
                 (emacsvox-eat--automatic-eligible-p))
        (setq emacsvox-eat--pending-profile-origin profile-origin))
      (setq emacsvox-eat--update-serial
            (1+ emacsvox-eat--update-serial)
            emacsvox-eat--screen-snapshot new)
      (when emacsvox-eat--alternate-submission
        (emacsvox-eat--check-alternate-display old new))
      ;; Invalidate the old screen before deciding whether to announce
      ;; the transition.  A background terminal can change applications.
      (when (and old (not (eq (plist-get old :alternate-screen)
                              (plist-get new :alternate-screen))))
        (when (and (eq emacsvox-eat-application-profile 'vim)
                   (not (or (emacsvox-eat--vim-resuming-p)
                            (and emacsvox-eat--vim-shell-command-until
                                 (<= (float-time) emacsvox-eat--vim-shell-command-until)))))
          (emacsvox-eat--vim-reset))
        (setq emacsvox-eat--alternate-multiline-input-p nil)
        (push (not (null (plist-get new :alternate-screen)))
              emacsvox-eat--pending-alternate-screen-transitions)
        (emacsvox-eat--cancel-completion)
        (emacsvox-eat--cancel-deletion)
        (setq navigation nil
              emacsvox-eat--recent-input nil
              emacsvox-eat--recent-navigation-intent nil
              emacsvox-eat--pending-navigation-intent nil
              emacsvox-eat--input-row-offset nil
              emacsvox-eat--input-start-row nil
              emacsvox-eat--input-row-anchor nil
              emacsvox-eat--last-screen-diff nil
              emacsvox-eat--last-changed-screen nil
              emacsvox-eat--last-status-text nil
              emacsvox-eat--last-status-spoken-at 0.0
              emacsvox-eat--last-completion-output nil
              emacsvox-eat--last-likely-focus nil
              emacsvox-eat--last-focus-presentation-identity nil))
      (if (or emacsvox-eat--interpretation-paused
              (not (emacsvox-eat--foreground-p))
              (null old)
              (not
               (equal
                (plist-get old :generation)
                (plist-get new :generation))))
          (progn
            (emacsvox-eat--discard-stale-focus)
            (emacsvox-eat--cancel-quiescence))
        (if emacsvox-eat--pending-screen-baseline
            (setq emacsvox-eat--pending-follow-live-p
                  (and emacsvox-eat--pending-follow-live-p
                       (emacsvox-eat--following-live-p))
                  emacsvox-eat--pending-automatic-p
                  (and emacsvox-eat--pending-automatic-p
                       (emacsvox-eat--automatic-eligible-p)))
          (setq emacsvox-eat--pending-screen-baseline old
                emacsvox-eat--pending-automatic-p
                (emacsvox-eat--automatic-eligible-p)
                emacsvox-eat--pending-follow-live-p
                (emacsvox-eat--following-live-p)
                emacsvox-eat--quiescence-started-at (float-time)))
        (setq emacsvox-eat--pending-user-input-p
              (or emacsvox-eat--pending-user-input-p
                  ;; Paste and delayed echoes can resemble status updates
                  ;; even after the individual key request is gone.
                  emacsvox-eat--output-skip-row-p
                  emacsvox-eat--paste-echo emacsvox-eat--paste-ended-at
                  emacsvox-eat--recent-input
                  (and (eq emacsvox-eat-application-profile 'vim) emacsvox-eat--vim-keys)
                  navigation
                  (emacsvox-eat--current-deletion-intent)
                  emacsvox-eat--completion-snapshot))
        (when navigation
          (emacsvox-eat--merge-pending-navigation-intent navigation))
        (setq emacsvox-eat--pending-screen-diff
              (emacsvox-eat--screen-diff
               emacsvox-eat--pending-screen-baseline new))
        (if (and (plist-get emacsvox-eat--pending-screen-diff :unchanged)
                 ;; In line mode a second clear can repaint the same prompt.
                 (not (plist-get emacsvox-eat--alternate-submission :clear-prompt))
                 ;; A yank or explicit redraw can leave every cell unchanged.
                 (not (and (eq emacsvox-eat-application-profile 'vim)
                           (emacsvox-eat--vim-unchanged-input-p)))
                 (zerop emacsvox-eat--collected-output-lines)
                 (null emacsvox-eat--unfinished-output)
                 (null emacsvox-eat--pending-prompt)
                 (null emacsvox-eat--pending-window-origin)
                 (null emacsvox-eat--pending-alternate-screen-transitions))
            (emacsvox-eat--cancel-quiescence)
          (emacsvox-eat--schedule-quiescence))))))

(defun emacsvox-eat--cancel-background-output-burst ()
  "Cancel the pending monitored background-output burst."
  (when (timerp emacsvox-eat--background-output-timer)
    (cancel-timer emacsvox-eat--background-output-timer))
  (setq emacsvox-eat--background-output-timer nil
        emacsvox-eat--background-output-started-at nil
        emacsvox-eat--background-output-pending-p nil))

(defun emacsvox-eat--clear-background-monitor-state ()
  "Forget pending and unread monitored background-output state."
  (emacsvox-eat--cancel-background-output-burst)
  (setq emacsvox-eat--unread-output-count 0
        emacsvox-eat--last-background-cue-at nil))

(defun emacsvox-eat--background-output-change-p (old new)
  "Return non-nil when OLD to NEW is monitorable terminal text output."
  (when (and old new)
    (let ((diff (emacsvox-eat--screen-diff old new)))
      (and (plist-get diff :comparable)
           (plist-get diff :text-changed)
           (not (plist-get diff :size-changed))))))

(defun emacsvox-eat--schedule-background-output-burst ()
  "Coalesce the current monitored background-output burst."
  (when (timerp emacsvox-eat--background-output-timer)
    (cancel-timer emacsvox-eat--background-output-timer))
  (let* ((now (float-time))
         (started-at
          (or emacsvox-eat--background-output-started-at now))
         (elapsed (max 0.0 (- now started-at)))
         (deadline-delay
          (max 0.0 (- emacsvox-eat--quiescence-maximum-delay elapsed)))
         (delay (min emacsvox-eat--quiescence-delay deadline-delay)))
    (setq emacsvox-eat--background-output-started-at started-at
          emacsvox-eat--background-output-pending-p t
          emacsvox-eat--background-output-serial
          (1+ emacsvox-eat--background-output-serial)
          emacsvox-eat--background-output-timer
          (run-at-time
           delay nil #'emacsvox-eat--finish-background-output-burst
           (current-buffer) emacsvox-eat--generation
           emacsvox-eat--background-output-serial))))

(defun emacsvox-eat--commit-background-output-burst ()
  "Commit one pending background-output burst to the unread count."
  (when emacsvox-eat--background-output-pending-p
    (emacsvox-eat--cancel-background-output-burst)
    (setq emacsvox-eat--unread-output-count
          (min most-positive-fixnum
               (1+ emacsvox-eat--unread-output-count)))
    t))

(defun emacsvox-eat--finish-background-output-burst
    (buffer generation serial)
  "Finish BUFFER's monitored background burst GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-eat-monitor-background-output
                 emacsvox-eat--background-output-timer
                 emacsvox-eat--background-output-pending-p
                 (= generation emacsvox-eat--generation)
                 (= serial emacsvox-eat--background-output-serial))
        (emacsvox-eat--commit-background-output-burst)
        (if (emacsvox-eat--selected-buffer-p)
            (emacsvox-eat--present-unread-output-count)
          (emacsvox-eat--cue-background-output))))))

(defun emacsvox-eat--window-selection-changed (window)
  "Report unread terminal output when WINDOW selects this EAT buffer."
  (if (and (window-live-p window)
           (eq window (selected-window))
           (emacsvox-eat--selected-buffer-p))
      (progn
        (emacsvox-eat--commit-background-output-burst)
        (emacsvox-eat--present-unread-output-count))
    (emacsvox-eat--check-foreground)))

(defun emacsvox-eat--clear-sensitive-screen-state ()
  "Forget content-bearing EAT observation state in the current buffer."
  (emacsvox-eat--discard-automatic-feedback)
  (emacsvox-eat--clear-prompt-state)
  (when (eq emacsvox-eat-application-profile 'vim) (emacsvox-eat--vim-reset))
  (emacsvox-eat--kill-review-buffer)
  (emacsvox-eat--clear-background-monitor-state)
  (emacsvox-eat--cancel-quiescence)
  (emacsvox-eat--cancel-completion)
  (emacsvox-eat--cancel-deletion)
  (emacsvox-eat--cancel-activity-action)
  (setq emacsvox-eat--screen-snapshot nil
        emacsvox-eat--unzoomed-location nil
        emacsvox-eat--profile-caller nil
        emacsvox-eat--mux-request nil
        emacsvox-eat--mux-prefix nil
        emacsvox-eat--last-decision nil
        emacsvox-eat--outer-screen nil
        emacsvox-eat--exit-follow-window nil
        emacsvox-eat--output-skip-row-p nil
        emacsvox-eat--paste-echo nil
        emacsvox-eat--paste-ended-at nil
        emacsvox-eat--recent-input nil
        emacsvox-eat--recent-navigation-intent nil
        emacsvox-eat--pending-navigation-intent nil
        emacsvox-eat--input-row-offset nil
        emacsvox-eat--input-start-row nil
        emacsvox-eat--input-row-anchor nil
        emacsvox-eat--last-screen-diff nil
        emacsvox-eat--last-changed-screen nil
        emacsvox-eat--last-likely-focus nil
        emacsvox-eat--last-focus-presentation-identity nil
        emacsvox-eat--last-status-text nil
        emacsvox-eat--last-status-spoken-at 0.0
        emacsvox-eat--last-completion-output nil
        emacsvox-eat--last-metadata-change nil
        emacsvox-eat--last-metadata-spoken-at nil))

(defun emacsvox-eat--clear-transient-state ()
  "Clear asynchronous EAT interaction state in the current buffer."
  (emacsvox-eat--clear-sensitive-screen-state)
  (setq emacsvox-eat-application-profile 'terminal
        emacsvox-eat--profile-choice 'automatic
        emacsvox-eat--vim-suspended nil
        emacsvox-eat--interpretation-paused nil
        emacsvox-eat--interaction-interrupted nil
        emacsvox-eat--alternate-screen-editing 'automatic
        emacsvox-eat--alternate-screen-output 'automatic
        emacsvox-eat--alternate-multiline-input-p nil
        emacsvox-eat--secure-input-active-p nil
        emacsvox-eat--visual-command-origin-p nil
        emacsvox-eat--last-bell-at nil
        emacsvox-eat--last-bell-spoken-at nil))

(defun emacsvox-eat--advance-generation ()
  "Invalidate asynchronous state and advance the current EAT generation."
  (emacsvox-eat--clear-transient-state)
  (setq emacsvox-eat--generation (1+ emacsvox-eat--generation))
  emacsvox-eat--generation)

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
    (setq emacsvox-eat--screen-snapshot (emacsvox-eat--capture-view t))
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
        (when (local-variable-p 'emacsvox-eat--generation)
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

(defun emacsvox-eat--terminal-buffer-p ()
  "Return non-nil for a normal or active Eshell-embedded EAT terminal."
  (or (derived-mode-p 'eat-mode)
      (and (derived-mode-p 'eshell-mode)
           eat-terminal
           (eat-term-live-p eat-terminal))))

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

(defun emacsvox-eat--setup-buffer-state ()
  "Initialize shared Emacsvox state for the current EAT terminal buffer."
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
  (add-hook 'change-major-mode-hook #'emacsvox-eat--clear-transient-state nil t)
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

(add-hook 'eat-mode-hook 'emacsvox-eat-mode-setup)

(defun emacsvox-eat--control-buffer ()
  "Return the EAT source controlled by the current terminal or review buffer."
  (cond
   ((emacsvox-eat--terminal-buffer-p) (current-buffer))
   ((derived-mode-p 'emacsvox-eat-review-mode)
    (if (and (buffer-live-p emacsvox-eat-review--source-buffer)
             (with-current-buffer emacsvox-eat-review--source-buffer
               (emacsvox-eat--terminal-buffer-p)))
        emacsvox-eat-review--source-buffer
      (user-error "The source EAT terminal is no longer available")))
   (t (user-error "This is not an EAT terminal or frozen review buffer"))))

(defun emacsvox-eat--automatic-profile (screen)
  "Choose an input reader from a newly exposed application in SCREEN."
  (if (and (plist-get screen :alternate-screen)
           (not (or emacsvox-eat--secure-input-active-p
                    (eq emacsvox-eat--output-skip-row-p 'protected) emacsvox-eat--paste-echo
                    (plist-get screen :mux-control) (plist-get screen :activity) (plist-get screen :reply-question)
                    (plist-get screen :pager) (plist-get screen :pager-resize)
                    (memq (caar (plist-get screen :layout)) '(multiplexer uncertain))))
           (emacsvox-eat--vim-display-p screen))
      'vim
    'terminal))

(defun emacsvox-eat--follow-application (old new)
  "Follow a newly visible editor or a return to the shell from OLD to NEW.
A Terminal override still needs to observe when the application ends."
  (cond
   ((eq (emacsvox-eat--automatic-profile new) 'vim)
    (unless emacsvox-eat--profile-caller
      (setq emacsvox-eat--profile-caller
            (if-let* (((eq (plist-get emacsvox-eat--activity-action :operation) 'launch))
                      (launch (plist-get emacsvox-eat--activity-action :before))
                      ((not (plist-get launch :direct)))
                      (caller (plist-get launch :parent))
                      ((emacsvox-eat--same-window-p (plist-get launch :area)
                                                    (emacsvox-eat--application-area new))))
                (list :row (plist-get caller :row) :fingerprint (plist-get caller :fingerprint)
                      :prompt-hash (secure-hash 'sha256 (plist-get caller :prompt)))
              'unknown)))
    (when (eq emacsvox-eat--profile-choice 'automatic)
      (emacsvox-eat--activate-profile 'vim)))
   ((and (eq emacsvox-eat--profile-choice 'terminal)
         (not (plist-get new :mux-control))
         (emacsvox-eat--alternate-prompt new)
         (or (plist-get new :activity-exit)
             (and (plist-get old :pager) (not (plist-get new :pager)))
             (and emacsvox-eat--profile-caller
                  (emacsvox-eat--vim-shell-return-p new nil emacsvox-eat--profile-caller 'override))))
    (emacsvox-eat--leave-application))))

(defun emacsvox-eat--activate-profile (profile)
  "Give PROFILE the next input without carrying keys between readers."
  (unless (and (eq profile emacsvox-eat-application-profile) (not emacsvox-eat--vim-suspended))
    (when (eq profile 'vim) (emacsvox-eat--vim-install-input-keys))
    (emacsvox-eat--vim-reset)
    ;; Recognising the editor completes the launch.  Interrupting it
    ;; instead would suppress the first announcement.
    (when (eq (plist-get emacsvox-eat--activity-action :operation) 'launch)
      (emacsvox-eat--cancel-activity-action))
    (emacsvox-eat--cancel-terminal-action)
    (setq emacsvox-eat--last-status-text nil
          emacsvox-eat--vim-suspended nil
          emacsvox-eat--last-decision nil
          emacsvox-eat-application-profile profile
          emacsvox-eat--last-likely-focus nil
          emacsvox-eat--last-focus-presentation-identity nil)))

(defun emacsvox-eat--set-application-profile (choice)
  "Apply CHOICE here and return a visible Vim prompt that needs an answer."
  (when (and (eq emacsvox-eat-application-profile 'vim) (not emacsvox-eat--profile-caller))
    (setq emacsvox-eat--profile-caller 'unknown))
  (unless (and (eq choice 'automatic) (eq emacsvox-eat--profile-choice 'automatic))
    (setq emacsvox-eat--profile-choice choice
          emacsvox-eat--pending-profile-origin nil)
    (emacsvox-eat--activate-profile
     (if (eq choice 'automatic) (emacsvox-eat--automatic-profile emacsvox-eat--screen-snapshot) choice)))
  (when (and (eq emacsvox-eat-application-profile 'vim) (not emacsvox-eat--secure-input-active-p))
    (when-let* ((prompt (emacsvox-eat--vim-entry-prompt emacsvox-eat--screen-snapshot)))
      (setq emacsvox-eat--last-status-text prompt))))

(defun emacsvox-eat--leave-application ()
  "End any override and forget the previous application's input."
  (setq emacsvox-eat--profile-scope (1+ emacsvox-eat--profile-scope)
        emacsvox-eat--profile-choice 'automatic
        emacsvox-eat--unzoomed-location nil
        emacsvox-eat--profile-caller nil)
  (emacsvox-eat--activate-profile 'terminal))

(defun emacsvox-eat-toggle-interpretation-pause ()
  "Pause or resume automatic speech for the current EAT process.
Pause terminal output, application feedback and raw key echo.  Keys still
reach EAT and explicit review remains available.  Resume from the current
screen without replaying updates.  This preserves your profile and speech
preferences.  From frozen review control the source terminal."
  (interactive)
  (let (paused)
    (with-current-buffer (emacsvox-eat--control-buffer)
      (emacsvox-eat--discard-automatic-feedback)
      (emacsvox-eat--cancel-quiescence)
      (emacsvox-eat--cancel-terminal-action)
      (when (eq emacsvox-eat-application-profile 'vim) (emacsvox-eat--vim-reset))
      (setq paused (not emacsvox-eat--interpretation-paused)
            emacsvox-eat--interpretation-paused paused
            emacsvox-eat--interaction-interrupted t
            emacsvox-eat--input-start-row nil
            emacsvox-eat--input-row-offset nil
            emacsvox-eat--input-row-anchor nil)
      (emacsvox-eat--diagnose-output 'discarded (if paused 'paused 'resumed)))
    (emacsvox-eat--submit
     (if paused "Terminal speech paused" "Terminal speech resumed")
     (emacsvox-eat--facts 'command-interaction 'state-changed)
     'state-change 'button)
    paused))

(defun emacsvox-eat-toggle-autospeak (&optional argument)
  "Toggle automatic foreground feedback for this EAT terminal.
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

(defun emacsvox-eat--set-alternate-policy (kind value)
  "Set this process's KIND of alternate feedback to VALUE.
Use `automatic', t or nil for automatic, on or off."
  (unless (memq value '(automatic t nil)) (error "Unknown EAT feedback choice"))
  (pcase-exhaustive kind
    ('editing
     (unless (eq value emacsvox-eat--alternate-screen-editing)
       (when (plist-get emacsvox-eat--screen-snapshot :alternate-screen)
         (emacsvox-eat--cancel-deletion)
         (emacsvox-eat--cancel-completion)
         (setq emacsvox-eat--recent-input nil
               emacsvox-eat--recent-navigation-intent nil
               emacsvox-eat--pending-navigation-intent nil
               emacsvox-eat--input-row-offset nil
               emacsvox-eat--input-start-row nil
               emacsvox-eat--input-row-anchor nil))
       (setq emacsvox-eat--alternate-screen-editing value)))
    ('output
     (unless (eq value emacsvox-eat--alternate-screen-output)
       (emacsvox-eat--cancel-activity-action)
       (emacsvox-eat--cancel-submission)
       (setq emacsvox-eat--pending-window-origin nil
             emacsvox-eat--alternate-screen-output value))))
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
  "Override automatic alternate-screen editing for this EAT process.
Automatic follows recognised tmux and GNU Screen shells, finder fields
and visible dialogue fields.  At a shell prompt, Up and Down read the
recalled command when it fits on the same row.
On also permits verified edits in other alternate screens.  Off suppresses
this editing feedback.  Output and the Vim profile remain independent.
Toggle based on the current layout, or enable with a positive prefix
ARGUMENT and disable with zero or a negative prefix.  Use EAT settings
to return to Automatic.  Frozen review controls its source terminal."
  (interactive "P")
  (emacsvox-eat--toggle-alternate 'editing argument))

(defun emacsvox-eat-toggle-alternate-screen-output (&optional argument)
  "Override automatic alternate-screen output for this EAT process.
Automatic follows recognised tmux and GNU Screen windows.  On also
permits other layouts and enables sending an empty Return at a confirmed
line-mode shell prompt.  Other programs can imitate that prompt.
With foreground speech enabled, Automatic and On announce position
changes in either profile.  Switching numbered tmux or GNU Screen
windows includes the visible window name, which can contain private text.
Off suppresses alternate output.  Direct pages, controls and Git staging
questions still use foreground speech at normal or verbose detail.
Toggle based on the current layout, or enable with a positive prefix
ARGUMENT and disable with zero or a negative prefix.  Use EAT settings
to return to Automatic.  Frozen review controls its source terminal."
  (interactive "P")
  (emacsvox-eat--toggle-alternate 'output argument))

(defun emacsvox-eat-toggle-background-monitoring (&optional argument)
  "Toggle content-free background-output monitoring for this EAT terminal.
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
  "Cycle terse, normal, and verbose policy for this EAT terminal.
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

(defun emacsvox-eat--selected-buffer-p ()
  "Return non-nil when the current EAT buffer is selected."
  (eq (current-buffer) (window-buffer (selected-window))))

(defun emacsvox-eat--foreground-p ()
  "Return non-nil when this terminal owns detectable keyboard focus.
On displays reporting unknown focus, selected-window ownership suffices."
  (and (emacsvox-eat--selected-buffer-p)
       (not (active-minibuffer-window))
       (or (not (display-graphic-p))
           (not (null (frame-focus-state (selected-frame)))))))

(defun emacsvox-eat--automatic-eligible-p ()
  "Return non-nil when new automatic terminal feedback is eligible."
  (and emacsvox-eat-autospeak
       (not emacsvox-eat--interpretation-paused)
       (emacsvox-eat--foreground-p)
       (emacsvox-eat--following-live-p)))

(defun emacsvox-eat--discard-automatic-feedback ()
  "Discard only this terminal's locally pending automatic feedback.
Ordered output has already been sent.  Never stop a shared speech process."
  (when (or emacsvox-eat--pending-automatic-p emacsvox-eat--pending-prompt
            emacsvox-eat--collected-output emacsvox-eat--unfinished-output)
    (emacsvox-eat--diagnose-output 'discarded 'automatic-feedback-boundary))
  (setq emacsvox-eat--pending-automatic-p nil
        emacsvox-eat--mux-prefix nil
        emacsvox-eat--mux-request nil
        emacsvox-eat--pending-window-origin nil
        emacsvox-eat--pending-profile-origin nil
        emacsvox-eat--pending-prompt nil
        emacsvox-eat--prompt-eligible-p nil)
  (emacsvox-eat--interrupt-activity-action)
  (emacsvox-eat--clear-output-frontier 'keep-paste)
  (when emacsvox-eat--terminal-id
    (dolist (owner (list tts-speaker-process tts-notify-process))
      (when owner
        (dolist (kind '(status metadata running-output))
          (emacsvox-aural-cancel-pending-deliveries
           owner (emacsvox-eat--terminal-delivery-key kind)))))))

(defun emacsvox-eat--check-foreground ()
  "Discard automatic feedback when this terminal loses eligibility."
  (let ((live (and (emacsvox-eat--foreground-p)
                   (emacsvox-eat--following-live-p))))
    ;; Requested input feedback can outlive autospeak, but belongs only to
    ;; the live terminal where the key was pressed.
    (unless live
      (emacsvox-eat--discard-stale-focus)
      (when (eq emacsvox-eat-application-profile 'vim) (emacsvox-eat--vim-reset))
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

(defun emacsvox-eat--remember-exit-position ()
  "Remember live follow before EAT renders the first chunk at process exit.
During shutdown EAT drains queued output without synchronizing window
point.  A later chunk can also move the cursor back onto a review point."
  (when (and (not emacsvox-eat--exit-follow-window)
             (processp emacsvox-eat--active-process)
             (memq (process-status emacsvox-eat--active-process) '(exit signal))
             (derived-mode-p 'eat-mode))
    (setq emacsvox-eat--exit-follow-window
          (if (and (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p))
              (selected-window)
            'review))))

(defun emacsvox-eat--following-live-p ()
  "Return non-nil when the selected EAT window follows its live cursor.
Editable line-mode input after the terminal extent also counts as live.
EAT exposes its line-mode state through the minor-mode variable."
  (and (emacsvox-eat--selected-buffer-p)
       (eat-term-live-p eat-terminal)
       (if emacsvox-eat--exit-follow-window
           (eq emacsvox-eat--exit-follow-window (selected-window))
         (or (= (eat-term-display-cursor eat-terminal)
                (window-point (selected-window)))
             (and (bound-and-true-p eat--line-mode)
                  (>= (window-point (selected-window))
                      (eat-term-end eat-terminal)))))))

;;; Speech-Enable Terminal Emulation:

(defun emacsvox-eat-update-hook ()
  "Speak an EAT update when its buffer is selected."
  (emacsvox-eat--install-bell-observer)
  (if emacsvox-eat--secure-input-active-p
      (emacsvox-eat--clear-sensitive-screen-state)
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
            (setq emacsvox-eat--recent-input nil)
            (when (and emacsvox-eat-monitor-background-output
                       (emacsvox-eat--background-output-change-p
                        old emacsvox-eat--screen-snapshot))
              (emacsvox-eat--schedule-background-output-burst)))
        (let* ((emacsvox-show-point t)
               (cursor (eat-term-display-cursor eat-terminal)))
          (if (or (plist-get emacsvox-eat--screen-snapshot :activity)
                  (plist-get emacsvox-eat--screen-snapshot :mux-control))
              (emacsvox-eat--speak-field-change old emacsvox-eat--screen-snapshot)
            (emacsvox-eat--speak-input-correlated-update cursor old)))))))

(provide 'emacsvox-eat-core)

;;; emacsvox-eat-core.el ends here
