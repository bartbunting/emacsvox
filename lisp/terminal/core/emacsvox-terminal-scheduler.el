;;; emacsvox-terminal-scheduler.el --- Settle changes in the selected terminal  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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
;; Release the burst before delivering its results so a new redraw can
;; begin while the previous response is being delivered.

;;; Code:

(require 'emacsvox-terminal-decision)
(require 'emacsvox-terminal-completion)
(require 'emacsvox-terminal-movement)
(require 'emacsvox-terminal-program-timing)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-terminal-autospeak)

(defvar-local emacsvox-terminal--pending-window-origin nil
  "Window identities and bounds before a move, without titles or contents.")

(defvar-local emacsvox-terminal--pending-screen-baseline nil
  "Screen snapshot at the beginning of the current update burst.")

(defvar-local emacsvox-terminal--pending-region-baseline nil
  "Full display at the beginning of a monitored burst, including other panes.")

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

(defconst emacsvox-terminal--shell-step-delay 0.02
  "Seconds to allow a second paint after a single confirmed shell arrow.")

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
  (when (and emacsvox-terminal-autospeak emacsvox-terminal--alternate-screen-output origin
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
        emacsvox-terminal--pending-region-baseline nil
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
            :region-baseline emacsvox-terminal--pending-region-baseline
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
             (emacsvox-terminal--settled-meter reading))))))))

(defun emacsvox-terminal--shell-step-ready-p ()
  "Whether the entire redraw still confirms one isolated shell arrow.
An emulator may report the same cursor twice for one paint."
  (and emacsvox-terminal--pending-navigation-intent
       (not emacsvox-terminal--recent-navigation-intent)
       emacsvox-terminal--pending-automatic-p emacsvox-terminal--pending-follow-live-p
       (equal (plist-get emacsvox-terminal--pending-screen-diff :changes) '(cursor))
       (not (or emacsvox-terminal--pending-window-origin
                emacsvox-terminal--pending-alternate-screen-transitions emacsvox-terminal--pending-profile-origin
                (emacsvox-terminal--mux-request-pending-p) emacsvox-terminal--activity-action
                emacsvox-terminal--alternate-submission emacsvox-terminal--pending-prompt
                emacsvox-terminal--program-timer (emacsvox-terminal--completion-pending-p)
                emacsvox-terminal--deletion-intent (emacsvox-terminal--output-pending-p)
                (emacsvox-terminal--paste-input-p) (emacsvox-terminal--protected-row-p)))
       (emacsvox-terminal--single-shell-step-p
        emacsvox-terminal--pending-navigation-intent
        emacsvox-terminal--pending-screen-baseline emacsvox-terminal--screen-snapshot)
       (or (not (plist-get emacsvox-terminal--screen-snapshot :alternate-screen))
           (emacsvox-terminal--alternate-editing-p))))

(defun emacsvox-terminal--arm-quiescence (delay)
  "Wait DELAY seconds before settling the current screen."
  (emacsvox-terminal--arm
   'emacsvox-terminal--quiescence-timer delay #'emacsvox-terminal--cancel-quiescence
   #'emacsvox-terminal--finish-quiescence (current-buffer)
   emacsvox-terminal--generation emacsvox-terminal--update-serial))

(defun emacsvox-terminal--confirm-shell-step (serial series due)
  "Settle SERIAL early only if no new input has started since SERIES.
A second key can arrive before its redraw.  In that case keep the
ordinary deadline DUE so the two movements can still be grouped."
  (when (= serial emacsvox-terminal--update-serial)
    (let ((remaining (- due (float-time))))
      (if (and (/= series emacsvox-terminal--output-series) (> remaining 0))
          (emacsvox-terminal--arm-quiescence remaining)
        (emacsvox-terminal--finish-quiescence (current-buffer) emacsvox-terminal--generation serial)))))

(defun emacsvox-terminal--schedule-quiescence ()
  "Restart the timer for the current selected terminal update burst."
  (let* ((now (float-time))
         (since (emacsvox-terminal--selection-since emacsvox-terminal--screen-snapshot))
         (stable (if since (max 0.0 (- now since)) 0.0))
         (deadline-delay
          (emacsvox-terminal--burst-remaining now emacsvox-terminal--quiescence-started-at))
         (delay (or (and emacsvox-terminal--alternate-submission (emacsvox-terminal--running-eligible-p)
                         (emacsvox-terminal--running-delay
                          (emacsvox-terminal--uncovered-view emacsvox-terminal--screen-snapshot)
                          deadline-delay))
                    (min (max 0.0 (- emacsvox-terminal--quiescence-delay stable)) deadline-delay)))
         (wait-until (emacsvox-terminal--mux-input-wait-until)))
    (when (and wait-until emacsvox-terminal--pending-window-origin
               (null emacsvox-terminal--pending-alternate-screen-transitions))
      (setq delay (max delay (- wait-until (float-time)))))
    (if (and (not since) (> delay emacsvox-terminal--shell-step-delay)
             (emacsvox-terminal--shell-step-ready-p))
        (emacsvox-terminal--arm
         'emacsvox-terminal--quiescence-timer emacsvox-terminal--shell-step-delay
         #'emacsvox-terminal--cancel-quiescence #'emacsvox-terminal--confirm-shell-step
         emacsvox-terminal--update-serial emacsvox-terminal--output-series (+ now delay))
      (emacsvox-terminal--arm-quiescence delay))))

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

(defun emacsvox-terminal--extend-burst (scope old display)
  "Merge SCOPE into a burst starting at OLD with the full DISPLAY.
All redraws must permit the same feedback.  Returning to the live
cursor cannot revive an earlier part of the burst."
  (let ((live (not (eq scope 'review)))
        (automatic (eq scope 'automatic)))
    (if emacsvox-terminal--pending-screen-baseline
        (setq emacsvox-terminal--pending-follow-live-p
              (and live emacsvox-terminal--pending-follow-live-p)
              emacsvox-terminal--pending-automatic-p
              (and automatic emacsvox-terminal--pending-automatic-p))
      (setq emacsvox-terminal--pending-screen-baseline old
            emacsvox-terminal--pending-region-baseline
            (and (emacsvox-terminal--monitoring-regions-p) display)
            emacsvox-terminal--pending-automatic-p automatic
            emacsvox-terminal--pending-follow-live-p live
            emacsvox-terminal--quiescence-started-at (float-time)))))

(defun emacsvox-terminal--aggregate-screen (old new navigation profile-input repeat display)
  "Merge OLD to NEW and pending NAVIGATION into the current burst.
PROFILE-INPUT associates an edit with a profile.  REPEAT requests a
result even when the last key left the visible cells unchanged.
DISPLAY is the previous full screen before isolating a pane."
  (if-let* ((old)
            ((equal (plist-get old :generation) (plist-get new :generation)))
            (scope (emacsvox-terminal--feedback-scope)))
      (emacsvox-terminal--extend-burst scope old display)
    (emacsvox-terminal--discard-stale-focus)
    (emacsvox-terminal--cancel-quiescence))
  (when emacsvox-terminal--pending-screen-baseline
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
              (emacsvox-terminal--completion-pending-p)))
    (when navigation
      (emacsvox-terminal--merge-pending-navigation-intent navigation))
    (setq emacsvox-terminal--pending-screen-diff
          (emacsvox-terminal--screen-diff
           emacsvox-terminal--pending-screen-baseline new))
    (if (and (plist-get emacsvox-terminal--pending-screen-diff :unchanged)
             ;; A monitored region can lie outside the active pane.
             (not (and emacsvox-terminal--pending-region-baseline
                       (not (equal (plist-get emacsvox-terminal--pending-region-baseline :rows)
                                   (plist-get (emacsvox-terminal--retained-display) :rows)))))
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

(provide 'emacsvox-terminal-scheduler)
;;; emacsvox-terminal-scheduler.el ends here
