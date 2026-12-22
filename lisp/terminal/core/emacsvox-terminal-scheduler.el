;;; emacsvox-terminal-scheduler.el --- Bound foreground and background update bursts  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

(defvar-local emacsvox-terminal--pending-window-origin nil
  "Window identities and bounds before a move, without titles or contents.")

(defvar-local emacsvox-terminal--pending-screen-baseline nil
  "Screen snapshot at the beginning of the current update burst.")

(defvar-local emacsvox-terminal--pending-screen-diff nil
  "Aggregate screen diff waiting for the terminal to become quiescent.")

(defvar-local emacsvox-terminal--pending-alternate-screen-transitions nil
  "Alternate-screen states crossed during the pending update burst.")

(defvar-local emacsvox-terminal--pending-automatic-p nil
  "Non-nil when the whole pending burst permits automatic feedback.")

(defvar-local emacsvox-terminal--pending-follow-live-p nil
  "Non-nil when every update in the pending burst followed the live cursor.")

(defvar-local emacsvox-terminal--pending-user-input-p nil
  "Non-nil when the current update burst followed terminal input.")

(defvar-local emacsvox-terminal--quiescence-started-at nil
  "Time at which the current bounded terminal update burst began.")

(defvar-local emacsvox-terminal--background-output-started-at nil
  "Time at which the pending monitored background-output burst began.")

(defvar-local emacsvox-terminal--background-output-serial 0
  "Monotonic serial number for monitored background-output updates.")

(defvar-local emacsvox-terminal--background-output-pending-p nil
  "Non-nil when a monitored background text change awaits quiescence.")

(defconst emacsvox-terminal--quiescence-delay 0.06
  "Seconds of quiet that finish one terminal screen update burst.")

(defun emacsvox-terminal--output-input-boundary (&optional submit insert)
  "Start an input transaction, identifying a SUBMIT or INSERT when known."
  ;; A status refresh can leave the last decision relevant. A new
  ;; input cannot inherit a result from an earlier key.
  (emacsvox-terminal--reset-feedback 'input)
  (setq emacsvox-terminal--pending-window-origin nil)
  (emacsvox-terminal--begin-interaction)
  ;; A fresh key can replace the document before its resize completes.
  (when (plist-get emacsvox-terminal--screen-snapshot :reader-hint)
    (emacsvox-terminal--refine-view :reader-hint nil))
  (emacsvox-terminal--begin-input-echo submit insert))

(defun emacsvox-terminal--mux-await-result (origin)
  "Settle a request from ORIGIN even when the multiplexer sends no redraw.
Preserve any real screen change already waiting for feedback."
  (when (and emacsvox-eat-autospeak emacsvox-terminal--alternate-screen-output origin
             (or (null emacsvox-terminal--pending-screen-baseline)
                 (plist-get emacsvox-terminal--pending-screen-baseline :mux-pending)))
    (setq emacsvox-terminal--pending-window-origin origin
          emacsvox-terminal--pending-screen-baseline
          (plist-put (copy-sequence emacsvox-terminal--screen-snapshot) :mux-pending t)
          emacsvox-terminal--pending-screen-diff (list :unchanged t)
          emacsvox-terminal--pending-automatic-p t
          emacsvox-terminal--pending-follow-live-p t
          emacsvox-terminal--quiescence-started-at (float-time))
    (emacsvox-terminal--schedule-quiescence)))

(defun emacsvox-terminal--release-update ()
  "Release one screen burst without affecting later input or collected output."
  (emacsvox-terminal--disarm 'emacsvox-terminal--quiescence-timer)
  (setq emacsvox-terminal--pending-screen-baseline nil
        emacsvox-terminal--pending-screen-diff nil
        emacsvox-terminal--pending-alternate-screen-transitions nil
        emacsvox-terminal--pending-window-origin nil
        emacsvox-terminal--pending-follow-live-p nil
        emacsvox-terminal--pending-automatic-p nil
        emacsvox-terminal--pending-user-input-p nil
        emacsvox-terminal--quiescence-started-at nil))

(defun emacsvox-terminal--await-mux-field (hint)
  "Wait for a real field redraw after early input associated with HINT."
  ;; The pending request would otherwise expire at the first quiet
  ;; interval.  Only drop the synthetic wait, never a real screen change.
  (when (and (plist-get emacsvox-terminal--pending-screen-baseline :mux-pending)
             (plist-get emacsvox-terminal--pending-screen-diff :unchanged))
    (emacsvox-terminal--release-update))
  (emacsvox-terminal--keep-opening-hint hint))

(defun emacsvox-terminal--cancel-quiescence ()
  "Cancel and clear the pending terminal update."
  (emacsvox-terminal--clear-collected-output)
  (emacsvox-terminal--take-navigation)
  (emacsvox-terminal--take-profile-origin)
  (emacsvox-terminal--release-update))

(defun emacsvox-terminal--take-update (exiting)
  "Detach the current burst, recording whether the terminal is EXITING."
  (prog1
      (list :rendered (emacsvox-terminal--take-rendered-output emacsvox-terminal--screen-snapshot)
            :baseline emacsvox-terminal--pending-screen-baseline
            :diff emacsvox-terminal--pending-screen-diff
            :snapshot emacsvox-terminal--screen-snapshot
            :window-origin emacsvox-terminal--pending-window-origin
            :profile-origin (emacsvox-terminal--take-profile-origin)
            :mux (emacsvox-terminal--take-mux-request)
            :navigation (emacsvox-terminal--take-navigation)
            :deletion emacsvox-terminal--deletion-intent
            :transitions (nreverse emacsvox-terminal--pending-alternate-screen-transitions)
            :automatic emacsvox-terminal--pending-automatic-p
            :live emacsvox-terminal--pending-follow-live-p
            :input emacsvox-terminal--pending-user-input-p
            :exiting exiting)
    (emacsvox-terminal--release-update)))

(defun emacsvox-terminal--finish-quiescence (buffer generation serial &optional terminal-exiting-p)
  "Finish the burst in BUFFER for GENERATION and SERIAL.
TERMINAL-EXITING-P selects the last recorded live position."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-terminal--quiescence-timer
                 (= generation emacsvox-terminal--generation)
                 (= serial emacsvox-terminal--update-serial))
        (pcase (emacsvox-terminal--observation-hold)
          ('protected-input (emacsvox-terminal--cancel-quiescence))
          ('pending-redraw
           ;; Retain the original comparison. The completed paint
           ;; schedules its own check, even after a long pause.
           (emacsvox-terminal--disarm 'emacsvox-terminal--quiescence-timer))
          (_
           (when-let* ((reading (emacsvox-terminal--settle-update
                                 (emacsvox-terminal--take-update terminal-exiting-p)))
                       ((not terminal-exiting-p)))
             (emacsvox-terminal--schedule-program
              (emacsvox-terminal--record-meter reading) nil 'settled))))))))

(defun emacsvox-terminal--schedule-quiescence ()
  "Restart the timer for the current selected terminal update burst."
  (let* ((now (float-time))
         (elapsed (max 0.0 (- now (or emacsvox-terminal--quiescence-started-at now))))
         (since (emacsvox-terminal--selection-since emacsvox-terminal--screen-snapshot))
         (stable (if since (max 0.0 (- now since)) 0.0))
         (deadline-delay
          (max 0.0 (- emacsvox-terminal--quiescence-maximum-delay elapsed)))
         (delay (or (and emacsvox-terminal--alternate-submission (emacsvox-terminal--running-eligible-p)
                         (emacsvox-terminal--running-delay
                          (emacsvox-terminal--uncovered-view emacsvox-terminal--screen-snapshot)
                          deadline-delay))
                    (min (max 0.0 (- emacsvox-terminal--quiescence-delay stable)) deadline-delay)))
         (wait-until (emacsvox-terminal--mux-wait-until
                      emacsvox-terminal--mux-request emacsvox-terminal--update-serial
                      emacsvox-terminal--screen-snapshot emacsvox-terminal--outer-screen)))
    (when (and wait-until emacsvox-terminal--pending-window-origin
               (null emacsvox-terminal--pending-alternate-screen-transitions))
      (setq delay (max delay (- wait-until (float-time)))))
    (emacsvox-terminal--arm 'emacsvox-terminal--quiescence-timer delay #'emacsvox-terminal--cancel-quiescence
                            #'emacsvox-terminal--finish-quiescence (current-buffer) emacsvox-terminal--generation emacsvox-terminal--update-serial)))

(defun emacsvox-terminal--withdraw-burst-feedback ()
  "Keep requested input feedback after automatic output loses eligibility."
  (setq emacsvox-terminal--pending-automatic-p nil
        emacsvox-terminal--pending-window-origin nil))

(defun emacsvox-terminal--cancel-output-actions ()
  "End requests that depend on the current output preference."
  (emacsvox-terminal--cancel-program)
  (emacsvox-terminal--cancel-activity-action)
  (emacsvox-terminal--cancel-submission)
  (setq emacsvox-terminal--pending-window-origin nil))

(defun emacsvox-terminal--remember-window-origin (origin)
  "Keep ORIGIN until the next burst settles, including a rapid return."
  (when origin (setq emacsvox-terminal--pending-window-origin origin)))

(defun emacsvox-terminal--resume-burst ()
  "Separate a fresh eligible update from an earlier discarded burst."
  ;; A fresh update can beat the timer for a discarded burst.  Keep
  ;; newly collected replies while starting from the last screen.
  (when (and emacsvox-terminal--pending-screen-baseline (not emacsvox-terminal--pending-automatic-p))
    (setq emacsvox-terminal--pending-screen-baseline nil
          emacsvox-terminal--pending-alternate-screen-transitions nil
          emacsvox-terminal--pending-user-input-p nil)))

(defun emacsvox-terminal--remember-grid-change (alternate)
  "Queue the change to ALTERNATE for the current burst."
  (push (not (null alternate)) emacsvox-terminal--pending-alternate-screen-transitions))

(defun emacsvox-terminal--aggregate-screen (old new navigation profile-input repeat)
  "Merge OLD to NEW and pending NAVIGATION into the current burst.
PROFILE-INPUT associates an edit with a profile.  REPEAT requests a
result even when the last key left the visible cells unchanged."
  (if (or emacsvox-terminal--interpretation-paused
          (not (emacsvox-terminal--foreground-p))
          (null old)
          (not
           (equal
            (plist-get old :generation)
            (plist-get new :generation))))
      (progn
        (emacsvox-terminal--discard-stale-focus)
        (emacsvox-terminal--cancel-quiescence))
    (if emacsvox-terminal--pending-screen-baseline
        (setq emacsvox-terminal--pending-follow-live-p
              (and emacsvox-terminal--pending-follow-live-p
                   (emacsvox-terminal--following-live-p))
              emacsvox-terminal--pending-automatic-p
              (and emacsvox-terminal--pending-automatic-p
                   (emacsvox-terminal--automatic-eligible-p)))
      (setq emacsvox-terminal--pending-screen-baseline old
            emacsvox-terminal--pending-automatic-p
            (emacsvox-terminal--automatic-eligible-p)
            emacsvox-terminal--pending-follow-live-p
            (emacsvox-terminal--following-live-p)
            emacsvox-terminal--quiescence-started-at (float-time)))
    (setq emacsvox-terminal--pending-user-input-p
          (or emacsvox-terminal--pending-user-input-p
              ;; Paste and delayed echoes can resemble status updates
              ;; even after the individual key request is gone.
              emacsvox-terminal--output-skip-row-p
              (emacsvox-terminal--paste-input-p)
              emacsvox-terminal--recent-input
              profile-input
              navigation
              (emacsvox-terminal--current-deletion-intent)
              emacsvox-terminal--completion-snapshot))
    (when navigation
      (emacsvox-terminal--merge-pending-navigation-intent navigation))
    (setq emacsvox-terminal--pending-screen-diff
          (emacsvox-terminal--screen-diff
           emacsvox-terminal--pending-screen-baseline new))
    (if (and (plist-get emacsvox-terminal--pending-screen-diff :unchanged)
             ;; In line mode a second clear can repaint the same prompt.
             (not (plist-get emacsvox-terminal--alternate-submission :clear-prompt))
             ;; A yank or explicit redraw can leave every cell unchanged.
             (not repeat)
             (not (emacsvox-terminal--output-pending-p))
             (null emacsvox-terminal--pending-prompt)
             (null emacsvox-terminal--pending-window-origin)
             (null emacsvox-terminal--pending-alternate-screen-transitions))
        (emacsvox-terminal--cancel-quiescence)
      (emacsvox-terminal--schedule-quiescence))))

(defun emacsvox-terminal--cancel-background-output-burst ()
  "Cancel the pending monitored background-output burst."
  (emacsvox-terminal--disarm 'emacsvox-terminal--background-output-timer)
  (setq emacsvox-terminal--background-output-started-at nil
        emacsvox-terminal--background-output-pending-p nil))

(defun emacsvox-terminal--clear-background-monitor-state ()
  "Forget pending and unread monitored background-output state."
  (emacsvox-terminal--cancel-background-output-burst)
  (emacsvox-terminal--acknowledge-background-output))

(defun emacsvox-terminal--background-output-change-p (old new)
  "Return non-nil when OLD to NEW is monitorable terminal text output."
  (when (and old new)
    (let ((diff (emacsvox-terminal--screen-diff old new)))
      (and (plist-get diff :comparable)
           (plist-get diff :text-changed)
           (not (plist-get diff :size-changed))))))

(defun emacsvox-terminal--schedule-background-output-burst ()
  "Coalesce the current monitored background-output burst."
  (let* ((now (float-time))
         (started-at
          (or emacsvox-terminal--background-output-started-at now))
         (elapsed (max 0.0 (- now started-at)))
         (deadline-delay
          (max 0.0 (- emacsvox-terminal--quiescence-maximum-delay elapsed)))
         (delay (min emacsvox-terminal--quiescence-delay deadline-delay)))
    (setq emacsvox-terminal--background-output-started-at started-at
          emacsvox-terminal--background-output-pending-p t
          emacsvox-terminal--background-output-serial
          (1+ emacsvox-terminal--background-output-serial))
    (emacsvox-terminal--arm 'emacsvox-terminal--background-output-timer delay #'emacsvox-terminal--commit-background-output-burst
                            #'emacsvox-terminal--finish-background-output-burst (current-buffer) emacsvox-terminal--generation
                            emacsvox-terminal--background-output-serial)))

(defun emacsvox-terminal--commit-background-output-burst ()
  "Commit one pending background-output burst to the unread count."
  (when emacsvox-terminal--background-output-pending-p
    (emacsvox-terminal--cancel-background-output-burst)
    (emacsvox-terminal--count-background-burst)
    t))

(defun emacsvox-terminal--finish-background-output-burst
    (buffer generation serial)
  "Finish BUFFER's monitored background burst GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-eat-monitor-background-output
                 emacsvox-terminal--background-output-timer
                 emacsvox-terminal--background-output-pending-p
                 (= generation emacsvox-terminal--generation)
                 (= serial emacsvox-terminal--background-output-serial))
        (emacsvox-terminal--commit-background-output-burst)
        (if (emacsvox-terminal--selected-buffer-p)
            (emacsvox-terminal--present-unread-output-count)
          (emacsvox-terminal--cue-background-output))))))

(defun emacsvox-terminal--program-eligible-p (&optional collecting)
  "Check focus, output policy and input protection for a live report.
While COLLECTING, a program may report before the first cursor is
painted.  Require a real live position when the timer fires."
  (and (or (emacsvox-terminal--automatic-eligible-p)
           (and collecting emacsvox-eat-autospeak (emacsvox-terminal--foreground-p)
                (not (emacsvox-terminal--cursor))))
       (not (or emacsvox-terminal--secure-input-active-p (emacsvox-terminal--paste-input-p)))
       (or emacsvox-terminal--alternate-screen-output (not (emacsvox-terminal--alternate-p)))))

(defun emacsvox-terminal--finish-program (&optional waited)
  "Speak the latest eligible report, allowing a pending question to settle.
WAITED means that the pending display already had its full time budget."
  (emacsvox-terminal--cancel-program)
  (when (emacsvox-terminal--program-eligible-p)
    (if (and (not waited) emacsvox-terminal--quiescence-timer
             (memq (plist-get emacsvox-terminal--program :state) '(working blocked))
             (or (plist-get emacsvox-terminal--program :row)
                 (emacsvox-terminal--question-at-cursor emacsvox-terminal--screen-snapshot)))
        (emacsvox-terminal--arm 'emacsvox-terminal--program-timer
                                emacsvox-terminal--quiescence-maximum-delay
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
   ((or quiet emacsvox-terminal--interpretation-paused)
    (emacsvox-terminal--cancel-program))
   ((not change) nil)
   ((not (emacsvox-terminal--selected-buffer-p))
    (emacsvox-terminal--cancel-program)
    (when (and emacsvox-eat-monitor-background-output (eq change 'attention))
      (emacsvox-terminal--schedule-background-output-burst)))
   ((not (emacsvox-terminal--program-eligible-p 'collecting))
    (emacsvox-terminal--cancel-program))
   ((and (eq change 'progress) (not (emacsvox-terminal--progress-due-p)))
    (emacsvox-terminal--cancel-program))
   ;; Don't move the deadline on every tick.  A change of task,
   ;; state or reason has already cancelled the old timer.
   ((not emacsvox-terminal--program-timer)
    (let ((delay (max (if settled 0 emacsvox-terminal--quiescence-delay)
                      (if (eq change 'progress)
                          (emacsvox-terminal--progress-delay (float-time))
                        0))))
      (if (zerop delay)
          (emacsvox-terminal--finish-program)
        (emacsvox-terminal--arm 'emacsvox-terminal--program-timer delay
                                #'emacsvox-terminal--cancel-program
                                #'emacsvox-terminal--finish-program))))))

(provide 'emacsvox-terminal-scheduler)
;;; emacsvox-terminal-scheduler.el ends here
