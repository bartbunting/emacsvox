;;; emacsvox-terminal-scheduler.el --- Bound foreground and background update bursts  -*- lexical-binding: t; -*-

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

;; Track changes from the first eligible display to the final redraw.
;; Release the burst before delivering its results.  Keep unread output
;; counts independent of requests about the selected display.

;;; Code:

(require 'emacsvox-terminal-decision)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-eat-autospeak)
(defvar emacsvox-eat-monitor-background-output)

(defvar-local emacsvox-eat--feedback-origin nil
  "Frame and speech attachment that began the current interaction.")

(defvar-local emacsvox-eat--pending-window-origin nil
  "Window identities and bounds before a move, without titles or contents.")

(defvar-local emacsvox-eat--pending-screen-baseline nil
  "Screen snapshot at the beginning of the current update burst.")

(defvar-local emacsvox-eat--pending-screen-diff nil
  "Aggregate screen diff waiting for the terminal to become quiescent.")

(defvar-local emacsvox-eat--pending-alternate-screen-transitions nil
  "Alternate-screen states crossed during the pending update burst.")

(defvar-local emacsvox-eat--pending-automatic-p nil
  "Non-nil when the whole pending burst permits automatic feedback.")

(defvar-local emacsvox-eat--pending-follow-live-p nil
  "Non-nil when every update in the pending burst followed the live cursor.")

(defvar-local emacsvox-eat--pending-user-input-p nil
  "Non-nil when the current update burst followed terminal input.")

(defvar-local emacsvox-eat--quiescence-started-at nil
  "Time at which the current bounded EAT update burst began.")

(defvar-local emacsvox-eat--background-output-started-at nil
  "Time at which the pending monitored background-output burst began.")

(defvar-local emacsvox-eat--background-output-serial 0
  "Monotonic serial number for monitored background-output updates.")

(defvar-local emacsvox-eat--background-output-pending-p nil
  "Non-nil when a monitored background text change awaits quiescence.")

(defconst emacsvox-eat--quiescence-delay 0.06
  "Seconds of quiet that finish one EAT screen update burst.")

(defun emacsvox-eat--output-input-boundary (&optional submit insert)
  "Start an input transaction, identifying a SUBMIT or INSERT when known."
  ;; A status refresh can leave the last decision relevant. A new
  ;; input cannot inherit a result from an earlier key.
  (emacsvox-eat--forget-feedback 'input)
  (setq emacsvox-eat--pending-window-origin nil)
  (emacsvox-eat--begin-interaction)
  ;; A fresh key can replace the document before its resize completes.
  (when (plist-get emacsvox-eat--screen-snapshot :reader-hint)
    (emacsvox-eat--refine-view :reader-hint nil))
  (emacsvox-eat--begin-input-echo submit insert))

(defun emacsvox-eat--mux-await-result (origin)
  "Settle a request from ORIGIN even when the multiplexer sends no redraw.
Preserve any real screen change already waiting for feedback."
  (when (and emacsvox-eat-autospeak emacsvox-eat--alternate-screen-output origin
             (or (null emacsvox-eat--pending-screen-baseline)
                 (plist-get emacsvox-eat--pending-screen-baseline :mux-pending)))
    (setq emacsvox-eat--pending-window-origin origin
          emacsvox-eat--pending-screen-baseline
          (plist-put (copy-sequence emacsvox-eat--screen-snapshot) :mux-pending t)
          emacsvox-eat--pending-screen-diff (list :unchanged t)
          emacsvox-eat--pending-automatic-p t
          emacsvox-eat--pending-follow-live-p t
          emacsvox-eat--quiescence-started-at (float-time))
    (emacsvox-eat--schedule-quiescence)))

(defun emacsvox-eat--release-update ()
  "Release one screen burst without affecting later input or collected output."
  (emacsvox-eat--disarm 'emacsvox-eat--quiescence-timer)
  (setq emacsvox-eat--pending-screen-baseline nil
        emacsvox-eat--pending-screen-diff nil
        emacsvox-eat--pending-alternate-screen-transitions nil
        emacsvox-eat--pending-window-origin nil
        emacsvox-eat--pending-follow-live-p nil
        emacsvox-eat--pending-automatic-p nil
        emacsvox-eat--pending-user-input-p nil
        emacsvox-eat--quiescence-started-at nil))

(defun emacsvox-eat--cancel-quiescence ()
  "Cancel and clear the pending EAT quiescence transaction."
  (emacsvox-eat--clear-collected-output)
  (emacsvox-eat--take-navigation)
  (emacsvox-eat--take-profile-origin)
  (emacsvox-eat--release-update))

(defun emacsvox-eat--take-update (exiting)
  "Detach the current burst, recording whether the terminal is EXITING."
  (prog1
      (list :rendered (emacsvox-eat--take-rendered-output emacsvox-eat--screen-snapshot)
            :baseline emacsvox-eat--pending-screen-baseline
            :diff emacsvox-eat--pending-screen-diff
            :snapshot emacsvox-eat--screen-snapshot
            :window-origin emacsvox-eat--pending-window-origin
            :profile-origin (emacsvox-eat--take-profile-origin)
            :mux (emacsvox-eat--take-mux-request)
            :navigation (emacsvox-eat--take-navigation)
            :deletion emacsvox-eat--deletion-intent
            :transitions (nreverse emacsvox-eat--pending-alternate-screen-transitions)
            :automatic emacsvox-eat--pending-automatic-p
            :live emacsvox-eat--pending-follow-live-p
            :input emacsvox-eat--pending-user-input-p
            :exiting exiting)
    (emacsvox-eat--release-update)))

(defun emacsvox-eat--finish-quiescence (buffer generation serial &optional terminal-exiting-p)
  "Finish the burst in BUFFER for GENERATION and SERIAL.
TERMINAL-EXITING-P selects the last recorded live position."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-eat--quiescence-timer
                 (= generation emacsvox-eat--generation)
                 (= serial emacsvox-eat--update-serial))
        (when-let* ((reading (emacsvox-eat--settle-update
                              (emacsvox-eat--take-update terminal-exiting-p)))
                    ((not terminal-exiting-p)))
          (emacsvox-terminal--schedule-program (emacsvox-terminal--record-meter reading) nil 'settled))))))

(defun emacsvox-eat--flush-quiescence-before-exit ()
  "Finish eligible output and explicit results before losing process state."
  (when emacsvox-eat--quiescence-timer
    (emacsvox-eat--call-at-origin
     (or emacsvox-eat--feedback-origin (emacsvox-eat--speech-origin)) #'emacsvox-eat--cancel-quiescence
     #'emacsvox-eat--finish-quiescence (current-buffer) emacsvox-eat--generation emacsvox-eat--update-serial 'terminal-exiting))
  (when (and emacsvox-terminal--program-timer
             (memq (plist-get emacsvox-terminal--program :state) '(done error cancelled)))
    (emacsvox-eat--call-at-origin
     emacsvox-eat--feedback-origin #'emacsvox-terminal--cancel-program
     #'emacsvox-terminal--finish-program)))

(defun emacsvox-eat--schedule-quiescence ()
  "Restart the timer for the current selected EAT update burst."
  (let* ((now (float-time))
         (elapsed (max 0.0 (- now (or emacsvox-eat--quiescence-started-at now))))
         (since (emacsvox-eat--selection-since emacsvox-eat--screen-snapshot))
         (stable (if since (max 0.0 (- now since)) 0.0))
         (deadline-delay
          (max 0.0 (- emacsvox-eat--quiescence-maximum-delay elapsed)))
         (delay (or (and emacsvox-eat--alternate-submission (emacsvox-eat--running-eligible-p)
                         (emacsvox-eat--running-delay
                          (emacsvox-eat--uncovered-view emacsvox-eat--screen-snapshot)
                          deadline-delay))
                    (min (max 0.0 (- emacsvox-eat--quiescence-delay stable)) deadline-delay)))
         (wait-until (emacsvox-eat--mux-wait-until
                      emacsvox-eat--mux-request emacsvox-eat--update-serial emacsvox-eat--screen-snapshot)))
    (when (and wait-until emacsvox-eat--pending-window-origin
               (null emacsvox-eat--pending-alternate-screen-transitions))
      (setq delay (max delay (- wait-until (float-time)))))
    (emacsvox-eat--arm 'emacsvox-eat--quiescence-timer delay #'emacsvox-eat--cancel-quiescence
                       #'emacsvox-eat--finish-quiescence (current-buffer) emacsvox-eat--generation emacsvox-eat--update-serial)))

(defun emacsvox-eat--discard-queued-output ()
  "Cancel this terminal's replaceable output on its original workers."
  (dolist (owner (list tts-speaker-process tts-notify-process))
    (when owner
      (dolist (kind '(status metadata running-output))
        (emacsvox-aural-cancel-pending-deliveries
         owner (emacsvox-eat--terminal-delivery-key kind))))))

(defun emacsvox-eat--discard-automatic-feedback ()
  "Discard only this terminal's locally pending automatic feedback.
Ordered output has already been sent.  Never stop a shared speech process."
  (when (or emacsvox-eat--pending-automatic-p emacsvox-eat--pending-prompt
            emacsvox-eat--collected-output emacsvox-eat--unfinished-output)
    (emacsvox-eat--diagnose-output 'discarded 'automatic-feedback-boundary))
  (emacsvox-eat--take-mux-request 'discard-prefix)
  (emacsvox-terminal--cancel-program)
  (emacsvox-eat--take-profile-origin)
  (setq emacsvox-eat--pending-automatic-p nil
        emacsvox-eat--pending-window-origin nil)
  (emacsvox-eat--discard-prompt 'ineligible)
  (emacsvox-eat--interrupt-activity-action)
  (emacsvox-eat--clear-output-frontier 'keep-paste)
  (when emacsvox-eat--terminal-id
    (if (and emacsvox-eat--feedback-origin (fboundp 'emacsvox-frame-speech-call))
        (emacsvox-frame-speech-call (cdr emacsvox-eat--feedback-origin) #'emacsvox-eat--discard-queued-output)
      (emacsvox-eat--discard-queued-output))))

(defun emacsvox-eat--release-origin ()
  "Retire this process's feedback destination."
  (setq emacsvox-eat--feedback-origin nil))

(defun emacsvox-eat--check-origin ()
  "Discard unfinished input when its frame or speech attachment changed.
Return non-nil across a change so the first new display can become a
baseline.  The same buffer may still be selected in the other frame."
  (let ((changed (and emacsvox-eat--feedback-origin (not (emacsvox-eat--origin-current-p emacsvox-eat--feedback-origin)))))
    (when changed
      (emacsvox-eat--discard-automatic-feedback)
      (emacsvox-eat--cancel-terminal-action)
      (emacsvox-eat--cancel-quiescence)
      (emacsvox-eat--discard-stale-focus)
      (emacsvox-eat--release-origin))
    (when (and (not emacsvox-eat--feedback-origin) (emacsvox-eat--selected-buffer-p))
      (setq emacsvox-eat--feedback-origin (emacsvox-eat--speech-origin)))
    changed))

(defun emacsvox-eat--cancel-output-actions ()
  "End requests that depend on the current output preference."
  (emacsvox-terminal--cancel-program)
  (emacsvox-eat--cancel-activity-action)
  (emacsvox-eat--cancel-submission)
  (setq emacsvox-eat--pending-window-origin nil))

(defun emacsvox-eat--retain-window-origin-p ()
  "Whether the current interaction can announce a new location."
  (and emacsvox-eat--alternate-screen-output
       (not emacsvox-eat--interaction-interrupted)
       (emacsvox-eat--automatic-eligible-p)))

(defun emacsvox-eat--redraw-boundary (old before new outer)
  "Classify the change from OLD in BEFORE to NEW in OUTER.
The first layout can arrive in the opening burst or after a blank
screen has deferred its announcement to the launch action.  In the
latter case return the announcement to the burst before the reader
releases that action."
  (let* ((deferred (and (plist-get emacsvox-eat--activity-action :entry)
                        (eq (plist-get emacsvox-eat--activity-action :operation) 'launch)))
         (opening (or deferred
                      (and (car emacsvox-eat--pending-alternate-screen-transitions)
                           emacsvox-eat--pending-automatic-p
                           (equal (plist-get emacsvox-eat--pending-screen-baseline :size)
                                  (plist-get old :size)))))
         (boundary (emacsvox-eat--mux-boundary
                    old before new outer (emacsvox-eat--profile-reader) opening)))
    (when (and deferred (eq boundary 'enter))
      (push t emacsvox-eat--pending-alternate-screen-transitions))
    boundary))

(defun emacsvox-eat--prepare-destination (old before new outer boundary)
  "Return the baseline, location and motion still valid for NEW.
OLD and BEFORE hold the active and outer views before this redraw.
BOUNDARY distinguishes a pane change from a temporarily hidden caption."
  (let* ((prior (plist-get old :mux-control))
         (mux (emacsvox-eat--mux-update old new (emacsvox-eat--mux-current-request)))
         (navigation (emacsvox-eat--current-navigation-intent))
         ;; A split can expose an empty region before the shell starts.
         (origin (and (plist-get mux :changed) (plist-get new :alternate-screen)
                      (emacsvox-eat--retain-window-origin-p)
                      (or emacsvox-eat--pending-window-origin (plist-get mux :origin)))))
    ;; A failed move answers the key without leaving the current pane.
    (when (emacsvox-eat--consume-motion-notice mux)
      (setq navigation nil)
      (when (emacsvox-eat--retain-window-origin-p)
        (setq origin (or origin (emacsvox-eat--window-locations old before)))))
    (when (eq boundary 'leave)
      (when (and emacsvox-eat--alternate-screen-output
                 (or emacsvox-eat--pending-window-origin
                     (not emacsvox-eat--interaction-interrupted))
                 (equal (plist-get old :generation) (plist-get new :generation))
                 (emacsvox-eat--automatic-eligible-p))
        (setq origin (or origin emacsvox-eat--pending-window-origin
                         (emacsvox-eat--window-locations old before))))
      ;; A switch away and back can fit inside one settling interval.
      (emacsvox-eat--leave-display old before new outer)
      (emacsvox-eat--cancel-quiescence)
      (emacsvox-eat--diagnose-output 'discarded 'window-changed)
      (emacsvox-eat--discard-prompt)
      (emacsvox-eat--cancel-completion 'reset)
      (emacsvox-eat--forget-input-row)
      (emacsvox-eat--reset-feedback 'pane)
      (setq old nil navigation nil))
    (when (emacsvox-eat--resume-profile prior new outer)
      (setq origin (or origin emacsvox-eat--pending-window-origin))
      (emacsvox-eat--cancel-quiescence)
      (setq old nil))
    (when origin (setq emacsvox-eat--pending-window-origin origin))
    ;; After protected input only independently collected replies can speak.
    (when (or origin
              (and (null old)
                   (or emacsvox-eat--collected-output emacsvox-eat--unfinished-output
                       emacsvox-eat--pending-prompt)))
      (setq old new))
    (list :baseline old :origin origin :navigation navigation)))

(defun emacsvox-eat--check-burst-eligibility ()
  "Separate a fresh eligible update from an earlier discarded burst."
  (if (not (emacsvox-eat--automatic-eligible-p))
      (emacsvox-eat--discard-automatic-feedback)
    ;; A fresh update can beat the timer for a discarded burst.  Keep
    ;; newly collected replies while starting from the last screen.
    (when (and emacsvox-eat--pending-screen-baseline (not emacsvox-eat--pending-automatic-p))
      (setq emacsvox-eat--pending-screen-baseline nil
            emacsvox-eat--pending-alternate-screen-transitions nil
            emacsvox-eat--pending-user-input-p nil))))

(defun emacsvox-eat--record-transition (old new navigation)
  "Record a change of grid from OLD to NEW, returning valid NAVIGATION.
A background terminal can change applications.  Drop obsolete input
even if neither the transition nor the final screen will be announced."
  (if (or (not old) (eq (plist-get old :alternate-screen)
                        (plist-get new :alternate-screen)))
      navigation
    (when-let* ((evidence (emacsvox-eat--profile-evidence))
                ((not (or (plist-get evidence :resuming) (plist-get evidence :temporary)))))
      (emacsvox-eat--profile-call :reset))
    (push (not (null (plist-get new :alternate-screen)))
          emacsvox-eat--pending-alternate-screen-transitions)
    (emacsvox-eat--cancel-completion 'reset)
    (emacsvox-eat--cancel-deletion)
    (emacsvox-eat--reset-editing 'screen)
    (emacsvox-eat--reset-feedback 'screen)
    nil))

(defun emacsvox-eat--aggregate-screen (old new navigation profile-input repeat)
  "Merge OLD to NEW and pending NAVIGATION into the current burst.
PROFILE-INPUT associates an edit with a profile.  REPEAT requests a
result even when the last key left the visible cells unchanged."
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
              (emacsvox-eat--paste-input-p)
              emacsvox-eat--recent-input
              profile-input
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
             (not repeat)
             (zerop emacsvox-eat--collected-output-lines)
             (null emacsvox-eat--unfinished-output)
             (null emacsvox-eat--pending-prompt)
             (null emacsvox-eat--pending-window-origin)
             (null emacsvox-eat--pending-alternate-screen-transitions))
        (emacsvox-eat--cancel-quiescence)
      (emacsvox-eat--schedule-quiescence))))

(defun emacsvox-eat--cancel-background-output-burst ()
  "Cancel the pending monitored background-output burst."
  (emacsvox-eat--disarm 'emacsvox-eat--background-output-timer)
  (setq emacsvox-eat--background-output-started-at nil
        emacsvox-eat--background-output-pending-p nil))

(defun emacsvox-eat--clear-background-monitor-state ()
  "Forget pending and unread monitored background-output state."
  (emacsvox-eat--cancel-background-output-burst)
  (emacsvox-eat--acknowledge-background-output))

(defun emacsvox-eat--background-output-change-p (old new)
  "Return non-nil when OLD to NEW is monitorable terminal text output."
  (when (and old new)
    (let ((diff (emacsvox-eat--screen-diff old new)))
      (and (plist-get diff :comparable)
           (plist-get diff :text-changed)
           (not (plist-get diff :size-changed))))))

(defun emacsvox-eat--schedule-background-output-burst ()
  "Coalesce the current monitored background-output burst."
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
          (1+ emacsvox-eat--background-output-serial))
    (emacsvox-eat--arm 'emacsvox-eat--background-output-timer delay #'emacsvox-eat--commit-background-output-burst
                       #'emacsvox-eat--finish-background-output-burst (current-buffer) emacsvox-eat--generation
                       emacsvox-eat--background-output-serial)))

(defun emacsvox-eat--commit-background-output-burst ()
  "Commit one pending background-output burst to the unread count."
  (when emacsvox-eat--background-output-pending-p
    (emacsvox-eat--cancel-background-output-burst)
    (emacsvox-eat--count-background-burst)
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

(defun emacsvox-terminal--program-eligible-p (&optional collecting)
  "Check focus, output policy and input protection for a live report.
While COLLECTING, a program may report before the first cursor is
painted.  Require a real live position when the timer fires."
  (and (or (emacsvox-eat--automatic-eligible-p)
           (and collecting emacsvox-eat-autospeak (emacsvox-eat--foreground-p)
                (not (emacsvox-terminal--cursor))))
       (not (or emacsvox-eat--secure-input-active-p (emacsvox-eat--paste-input-p)))
       (or emacsvox-eat--alternate-screen-output (not (emacsvox-terminal--alternate-p)))))

(defun emacsvox-terminal--finish-program (&optional waited)
  "Speak the latest eligible report, allowing a pending question to settle.
WAITED means that the pending display already had its full time budget."
  (emacsvox-terminal--cancel-program)
  (when (emacsvox-terminal--program-eligible-p)
    (if (and (not waited) emacsvox-eat--quiescence-timer
             (memq (plist-get emacsvox-terminal--program :state) '(working blocked))
             (or (plist-get emacsvox-terminal--program :row)
                 (emacsvox-eat--question-at-cursor emacsvox-eat--screen-snapshot)))
        (emacsvox-eat--arm 'emacsvox-terminal--program-timer
                           emacsvox-eat--quiescence-maximum-delay
                           #'emacsvox-terminal--cancel-program
                           #'emacsvox-terminal--finish-program 'waited)
      (emacsvox-terminal--present-program))))

(defun emacsvox-terminal--program-update (id report &optional quiet)
  "Observe the program's REPORT for task ID.
QUIET updates a restored session without announcing earlier activity."
  (emacsvox-terminal--schedule-program (emacsvox-terminal--record-report id report) quiet))

(defun emacsvox-terminal--schedule-program (change quiet &optional settled)
  "Schedule CHANGE unless QUIET.  A SETTLED display has already waited."
  (cond
   ((or quiet emacsvox-eat--interpretation-paused)
    (emacsvox-terminal--cancel-program))
   ((not change) nil)
   ((not (emacsvox-eat--selected-buffer-p))
    (emacsvox-terminal--cancel-program)
    (when (and emacsvox-eat-monitor-background-output (eq change 'attention))
      (emacsvox-eat--schedule-background-output-burst)))
   ((not (emacsvox-terminal--program-eligible-p 'collecting))
    (emacsvox-terminal--cancel-program))
   ((and (eq change 'progress) (not (emacsvox-terminal--progress-due-p)))
    (emacsvox-terminal--cancel-program))
   ;; Don't move the deadline on every tick.  A change of task,
   ;; state or reason has already cancelled the old timer.
   ((not emacsvox-terminal--program-timer)
    (let ((delay (max (if settled 0 emacsvox-eat--quiescence-delay)
                      (if (eq change 'progress)
                          (emacsvox-terminal--progress-delay (float-time))
                        0))))
      (if (zerop delay)
          (emacsvox-terminal--finish-program)
        (emacsvox-eat--arm 'emacsvox-terminal--program-timer delay
                           #'emacsvox-terminal--cancel-program
                           #'emacsvox-terminal--finish-program))))))

(provide 'emacsvox-terminal-scheduler)
;;; emacsvox-terminal-scheduler.el ends here
