;;; emacsvox-terminal-transition.el --- Handle changes of terminal context  -*- lexical-binding: t; -*-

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

;; Keep independent output through inspection.  A change of destination
;; invalidates pending work on its original speech endpoint.  Only a
;; protected send or a process change also destroys frozen review.
;; The scheduler owns timers and comparisons.  Each state owner clears
;; its own data.

;;; Code:

(require 'emacsvox-terminal-scheduler)
(require 'emacsvox-terminal-draft-completion)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-terminal-autospeak)

(defvar-local emacsvox-terminal--feedback-origin nil
  "Frame and speech attachment that began the current interaction.")

(defun emacsvox-terminal--discard-queued-output ()
  "Cancel this terminal's replaceable output on its original workers."
  (dolist (owner (list tts-speaker-process tts-notify-process))
    (when owner
      (dolist (kind '(status metadata running-output))
        (emacsvox-aural-cancel-pending-deliveries
         owner (emacsvox-terminal--delivery-key kind))))))

(defun emacsvox-terminal--automatic-feedback-pending-p ()
  "Whether a burst, prompt or collected output is awaiting a decision."
  (or emacsvox-terminal--pending-automatic-p emacsvox-terminal--pending-prompt
      (emacsvox-terminal--output-pending-p)))

(defun emacsvox-terminal--discard-automatic-feedback ()
  "Discard only this terminal's locally pending automatic feedback.
Ordered output has already been sent.  Never stop a shared speech process."
  (when (emacsvox-terminal--automatic-feedback-pending-p)
    (emacsvox-terminal--diagnose-output 'discarded 'automatic-feedback-boundary))
  (emacsvox-terminal--take-mux-request 'discard-prefix)
  (emacsvox-terminal--cancel-program)
  (emacsvox-terminal--take-profile-origin)
  (emacsvox-terminal--withdraw-burst-feedback)
  (emacsvox-terminal--discard-prompt 'ineligible)
  (emacsvox-terminal--interrupt-activity-action)
  (emacsvox-terminal--clear-output-frontier 'keep-paste)
  (when emacsvox-terminal--id
    (if (and emacsvox-terminal--feedback-origin (fboundp 'emacsvox-frame-speech-call))
        (emacsvox-frame-speech-call (cdr emacsvox-terminal--feedback-origin) #'emacsvox-terminal--discard-queued-output)
      (emacsvox-terminal--discard-queued-output))))

(defun emacsvox-terminal--current-response ()
  "Classify what Stop or inspection would interrupt in this terminal."
  (emacsvox-terminal--input-response
   (cond (emacsvox-terminal--pending-window-origin 'window)
         (emacsvox-terminal--pending-alternate-screen-transitions 'entry))
   emacsvox-terminal--pending-user-input-p))

(defun emacsvox-terminal--interrupt-interaction (&optional boundary)
  "Withdraw feedback that cannot survive BOUNDARY, normally Stop.
Leave independent output eligible during inspection.  A pane or frame
change also invalidates comparisons with the old display."
  (let* ((boundary (or boundary 'stop))
         (response (unless (memq boundary '(pause status)) (emacsvox-terminal--current-response)))
         (detail (unless (eq boundary 'pause)
                   (emacsvox-terminal--interruption-detail
                    boundary response (emacsvox-terminal--pending-report)
                    (emacsvox-terminal--automatic-feedback-pending-p))))
         (expired (emacsvox-terminal--interruption-expiry boundary response)))
    (when (and emacsvox-terminal--recording (memq boundary '(focus origin)))
      (emacsvox-terminal--take-recording))
    (dolist (group expired)
      (pcase group
        ('report (emacsvox-terminal--cancel-program))
        ('prefix (emacsvox-terminal--take-mux-request 'discard-prefix))
        ('burst (emacsvox-terminal--cancel-quiescence))
        ('automatic (emacsvox-terminal--discard-automatic-feedback))
        ('profile (emacsvox-terminal--profile-call :reset))
        ('input (emacsvox-terminal--cancel-terminal-action))
        ('prompt (emacsvox-terminal--discard-prompt)
                 (emacsvox-terminal--cancel-completion 'reset))
        ('row (emacsvox-terminal--forget-input-row))
        (_ (emacsvox-terminal--expire-activity group))))
    (cond
     ((eq boundary 'pane)
      (emacsvox-terminal--diagnose-output 'discarded 'window-changed detail))
     (detail (emacsvox-terminal--diagnose-output 'discarded 'interrupted detail)))))

(defun emacsvox-terminal--toggle-pause ()
  "Discard pending feedback and return the new pause state for this process."
  (emacsvox-terminal--interrupt-interaction 'pause)
  (setq emacsvox-terminal--interpretation-paused (not emacsvox-terminal--interpretation-paused))
  (emacsvox-terminal--diagnose-output
   'discarded (if emacsvox-terminal--interpretation-paused 'paused 'resumed))
  emacsvox-terminal--interpretation-paused)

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

(defun emacsvox-terminal--release-origin ()
  "Retire this process's feedback destination."
  (setq emacsvox-terminal--feedback-origin nil))

(defun emacsvox-terminal--check-origin ()
  "Discard unfinished input when its frame or speech attachment changed.
Return non-nil across a change so the first new display can become a
baseline.  The same buffer may still be selected in the other frame."
  (let ((changed (and emacsvox-terminal--feedback-origin
                      (not (emacsvox-terminal--origin-current-p emacsvox-terminal--feedback-origin)))))
    (when changed
      (emacsvox-terminal--interrupt-interaction 'origin)
      (emacsvox-terminal--discard-stale-focus)
      (emacsvox-terminal--release-origin))
    (when (and (not emacsvox-terminal--feedback-origin) (emacsvox-terminal--selected-buffer-p))
      (setq emacsvox-terminal--feedback-origin (emacsvox-terminal--speech-origin)))
    changed))

(defun emacsvox-terminal--check-foreground ()
  "Discard automatic feedback when this terminal loses eligibility."
  (let ((live (emacsvox-terminal--live-foreground-p)))
    (when live (emacsvox-terminal--check-origin))
    ;; Requested input feedback can outlive autospeak, but belongs only to
    ;; the live terminal where the key was pressed.
    (cond
     ((not live)
      (emacsvox-terminal--discard-stale-focus)
      (emacsvox-terminal--interrupt-interaction 'focus))
     ((or (not emacsvox-terminal-autospeak) emacsvox-terminal--interpretation-paused)
      (emacsvox-terminal--discard-automatic-feedback))
     ((not emacsvox-terminal--output-frontier)
      (emacsvox-terminal--resume-at-grid-end)))))

(defun emacsvox-terminal--check-burst-eligibility ()
  "Drop ineligible feedback or resume from the most recent display."
  (if (emacsvox-terminal--automatic-eligible-p)
      (emacsvox-terminal--resume-burst)
    (emacsvox-terminal--discard-automatic-feedback)))

(defun emacsvox-terminal--classify-redraw (old before new outer)
  "Classify the change from OLD in BEFORE to NEW in OUTER.
The first layout can arrive in the opening burst or after a blank
screen has deferred its announcement to the launch action.  In the
latter case return the announcement to the burst before the reader
releases that action."
  (let* ((deferred (and (emacsvox-terminal--entry-deferred-p emacsvox-terminal--activity-action)
                        (eq (plist-get emacsvox-terminal--activity-action :operation) 'launch)))
         (opening (or deferred
                      (and (car emacsvox-terminal--pending-alternate-screen-transitions)
                           emacsvox-terminal--pending-automatic-p
                           (equal (plist-get emacsvox-terminal--pending-screen-baseline :size)
                                  (plist-get old :size)))))
         (boundary (emacsvox-terminal--mux-boundary
                    old before new outer (emacsvox-terminal--profile-reader) opening)))
    (when (and deferred (eq boundary 'enter))
      (emacsvox-terminal--remember-grid-change t))
    boundary))

(defun emacsvox-terminal--retain-window-origin-p ()
  "Whether the current interaction can announce a new location."
  (and emacsvox-terminal--alternate-screen-output
       (not emacsvox-terminal--interaction-interrupted)
       (emacsvox-terminal--automatic-eligible-p)))

(defun emacsvox-terminal--prepare-destination (old before new outer boundary)
  "Return the baseline, location and motion still valid for NEW.
OLD and BEFORE hold the active and outer views before this redraw.
BOUNDARY distinguishes a pane change from a temporarily hidden caption."
  (let* ((prior (plist-get old :mux-control))
         (mux (emacsvox-terminal--mux-update old new (emacsvox-terminal--mux-current-request)))
         (navigation (emacsvox-terminal--current-navigation-intent))
         ;; A split can expose an empty region before the shell starts.
         (origin (and (plist-get mux :changed) (plist-get new :alternate-screen)
                      (emacsvox-terminal--retain-window-origin-p)
                      (or emacsvox-terminal--pending-window-origin (plist-get mux :origin)))))
    ;; A failed move answers the key without leaving the current pane.
    (when (emacsvox-terminal--consume-motion-notice mux)
      (setq navigation nil)
      (when (emacsvox-terminal--retain-window-origin-p)
        (setq origin (or origin (emacsvox-terminal--window-locations old before)))))
    (when (eq boundary 'leave)
      (when (and emacsvox-terminal--alternate-screen-output
                 (or emacsvox-terminal--pending-window-origin
                     (not emacsvox-terminal--interaction-interrupted))
                 (equal (plist-get old :generation) (plist-get new :generation))
                 (emacsvox-terminal--automatic-eligible-p))
        (setq origin (or origin emacsvox-terminal--pending-window-origin
                         (emacsvox-terminal--window-locations old before))))
      ;; A switch away and back can fit inside one settling interval.
      (let ((prefix (emacsvox-terminal--take-mux-prefix)))
        (emacsvox-terminal--interrupt-interaction 'pane)
        (emacsvox-terminal--restore-mux-prefix prefix prior new outer))
      (emacsvox-terminal--leave-display old before new outer)
      (emacsvox-terminal--reset-feedback 'pane)
      (setq old nil navigation nil))
    (when (emacsvox-terminal--resume-profile prior new outer)
      (setq origin (or origin emacsvox-terminal--pending-window-origin))
      (emacsvox-terminal--cancel-quiescence)
      (setq old nil))
    (emacsvox-terminal--remember-window-origin origin)
    ;; After protected input only independently collected replies can speak.
    (when (or origin
              (and (null old)
                   (or (emacsvox-terminal--output-pending-p)
                       emacsvox-terminal--pending-prompt)))
      (setq old new))
    (list :baseline old :origin origin :navigation navigation)))

(defun emacsvox-terminal--reset-display-input (boundary)
  "Forget edits and review results belonging to the previous display.
Protected input can interrupt a multiline command on the same grid."
  (emacsvox-terminal--cancel-completion 'reset)
  (emacsvox-terminal--cancel-deletion)
  (emacsvox-terminal--reset-editing (if (eq boundary 'protected) 'row boundary))
  (emacsvox-terminal--reset-feedback boundary))

(defun emacsvox-terminal--record-transition (old new navigation)
  "Record a change of grid from OLD to NEW, returning valid NAVIGATION.
A background terminal can change applications.  Drop obsolete input
even if neither the transition nor the final screen will be announced."
  (if (or (not old) (eq (plist-get old :alternate-screen)
                        (plist-get new :alternate-screen)))
      navigation
    (when-let* ((evidence (emacsvox-terminal--profile-evidence))
                ((not (or (plist-get evidence :resuming) (plist-get evidence :temporary)))))
      (emacsvox-terminal--profile-call :reset))
    (emacsvox-terminal--remember-grid-change (plist-get new :alternate-screen))
    (emacsvox-terminal--reset-display-input 'screen)
    nil))

(defun emacsvox-terminal--discard-display-feedback (boundary)
  "Forget observations and queued speech that cannot cross BOUNDARY.
A screen of uncertain origin leaves an existing frozen review intact."
  (emacsvox-terminal--discard-automatic-feedback)
  (emacsvox-terminal--clear-prompt-state)
  (emacsvox-terminal--forget-input-echo)
  (emacsvox-terminal--profile-call :reset)
  (emacsvox-terminal--clear-background-monitor-state)
  (emacsvox-terminal--cancel-quiescence)
  (emacsvox-terminal--cancel-activity-action)
  (emacsvox-terminal--forget-interaction (eq boundary 'process))
  (emacsvox-terminal--reset-display-input boundary))

(defun emacsvox-terminal--forget-session-reviews ()
  "Forget reviews and diagnostics at a process or protected input boundary."
  (when emacsvox-terminal--recording (emacsvox-terminal--take-recording))
  (emacsvox-terminal--forget-results)
  (emacsvox-terminal--kill-review-buffer))

(defun emacsvox-terminal--clear-sensitive-screen-state (&optional protected reset)
  "Forget display content, remaining in PROTECTED input when requested.
A process RESET also clears temporary overrides and records such as bell timing."
  (emacsvox-terminal--discard-display-feedback (if reset 'process 'protected))
  (emacsvox-terminal--release-origin)
  (emacsvox-terminal--forget-session-reviews)
  (emacsvox-terminal--publish-views nil nil)
  (emacsvox-terminal--reset-display-scope protected)
  (emacsvox-terminal--finish-draft)
  (when reset
    (setq emacsvox-terminal--interpretation-paused nil
          emacsvox-terminal--alternate-screen-editing 'automatic
          emacsvox-terminal--alternate-screen-output 'automatic)))

(defun emacsvox-terminal--flush-quiescence-before-exit ()
  "Finish eligible output and explicit results before losing process state."
  (when emacsvox-terminal--quiescence-timer
    (emacsvox-terminal--call-at-origin
     (or emacsvox-terminal--feedback-origin (emacsvox-terminal--speech-origin)) #'emacsvox-terminal--cancel-quiescence
     #'emacsvox-terminal--finish-quiescence (current-buffer) emacsvox-terminal--generation emacsvox-terminal--update-serial 'terminal-exiting))
  (when (and emacsvox-terminal--program-timer
             (memq (plist-get emacsvox-terminal--program :state) '(done error cancelled)))
    (emacsvox-terminal--call-at-origin
     emacsvox-terminal--feedback-origin #'emacsvox-terminal--cancel-program
     #'emacsvox-terminal--finish-program)))

(provide 'emacsvox-terminal-transition)
;;; emacsvox-terminal-transition.el ends here
