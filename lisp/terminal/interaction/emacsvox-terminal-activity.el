;;; emacsvox-terminal-activity.el --- Follow terminal application actions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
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

;; Ask the registered readers which control owns the current action.
;; Track its response across redraws, expiry and return to the caller.

;;; Code:

(require 'emacsvox-terminal-render)
(require 'emacsvox-terminal-presentation)
(require 'emacsvox-terminal-lifecycle)
(require 'emacsvox-terminal-registry)
(eval-when-compile (require 'cl-lib))

(defvar emacsvox-eat-verbosity)

(defconst emacsvox-terminal--activity-view-timeout 3.0
  "Maximum association in seconds for a full application view repaint.")

(defun emacsvox-terminal--profile-evidence ()
  "Return time-sensitive evidence about this profile's pending interaction."
  (when-let* ((method (plist-get (emacsvox-terminal--profile-reader) :evidence)))
    (funcall method (float-time))))

(defun emacsvox-terminal--capturing-activity (screen)
  "Return the activity in SCREEN that owns all keys, including field edits."
  (when-let* ((activity (plist-get screen :activity))
              ((not (emacsvox-terminal--reader-property activity :selective))))
    activity))

(defun emacsvox-terminal--current-activity (screen)
  "Return the retained or pending application for orientation in SCREEN."
  (or (plist-get screen :activity) (plist-get (emacsvox-terminal--tracked-action) :before)))

(defun emacsvox-terminal--reader-context (screen)
  "Return the active profile or retained activity on SCREEN for explicit review."
  (or (and (emacsvox-terminal--profile-reader)
           (list :kind emacsvox-eat-application-profile))
      (emacsvox-terminal--current-activity screen)
      (and (plist-get screen :size) (plist-get screen :alternate-screen)
           (emacsvox-terminal--reader-first :recover screen))))

(defun emacsvox-terminal--begin-activity-action (activity operation &rest evidence)
  "Wait for OPERATION in ACTIVITY with the initial EVIDENCE for that action."
  (emacsvox-terminal--start-reader-plan
   (append
    (list :before activity :operation operation
          :timeout (cond ((or (eq operation 'view)
                              (memq operation (emacsvox-terminal--reader-property activity :view-operations)))
                          'view)
                         ((memq operation '(launch edit)) 'completion))
          :expiry (unless (eq operation 'launch) 'activity-unconfirmed))
    evidence)))

(defun emacsvox-terminal--unconfirmed-entry (action)
  "Announce the screen once if ACTION expires before a confirmed result."
  (when (and (plist-get action :entry)
             (eq emacsvox-eat-application-profile 'terminal)
             (not emacsvox-terminal--secure-input-active-p) (not emacsvox-terminal--interaction-interrupted)
             (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)
             (emacsvox-terminal--automatic-eligible-p))
    (emacsvox-terminal--present-alternate-screen-transitions '(t))))

(defun emacsvox-terminal--activity-expired (action)
  "Retain the reason for expiring ACTION and finish a deferred entry."
  (when-let* ((reason (plist-get action :expiry)))
    (emacsvox-terminal--diagnose-output 'retained reason))
  (emacsvox-terminal--unconfirmed-entry action))

(defun emacsvox-terminal--start-reader-plan (plan)
  "Arm a reader PLAN after successful input."
  (let ((delay (pcase (plist-get plan :timeout)
                 ('completion emacsvox-terminal--completion-timeout)
                 ('view emacsvox-terminal--activity-view-timeout)
                 ('reply nil)
                 (_ emacsvox-terminal--navigation-timeout))))
    (when-let* (((plist-get plan :follow-reply))
                (origin (plist-get plan :origin))
                ((plist-get origin :alternate-screen)))
      (emacsvox-terminal--expect-shell-reply origin))
    (emacsvox-terminal--schedule-activity plan delay #'emacsvox-terminal--activity-expired)
    (when-let* ((waiting (plist-get plan :waiting)))
      (emacsvox-terminal--diagnose-output 'waiting waiting))))

(defun emacsvox-terminal--reply-key-p (screen event count)
  "Whether one EVENT belongs to the running reply on SCREEN.
Do not carry the reply across repeated keys, a prompt or another control."
  (when-let* ((action (emacsvox-terminal--tracked-action))
              ((eq (plist-get action :timeout) 'reply))
              ((eql count 1))
              ((not (or (plist-get screen :activity) (plist-get screen :mux-control)
                        (plist-get screen :reader-field)))))
    (memq event (emacsvox-terminal--reader-property (plist-get action :before) :reply-keys))))

(defun emacsvox-terminal--navigation-plan (screen event action direction count)
  "Check EVENT with ACTION, DIRECTION and COUNT against readers of SCREEN."
  (when-let* ((intent (emacsvox-terminal--reader-first :interpret screen event action direction count))
              (plan (if (eq intent 'return) (emacsvox-terminal--return-plan screen) intent))
              (before (plist-get plan :before))
              ((or (plist-get before :direct)
                   (emacsvox-terminal--alternate-feedback-p emacsvox-terminal--alternate-screen-output
                                                    (plist-get before :area)))))
    plan))

(defun emacsvox-terminal--receive-submission (action screen now)
  "Offer an unclaimed submission to a replacement display on SCREEN at NOW.
A prompt on the last row can look like a document.  In a multiplexer
the new display must have replaced the command that started ACTION."
  (when-let* (((eq (plist-get action :operation) 'submit))
              (origin (plist-get action :origin))
              (result (emacsvox-terminal--reader-first :receive action origin screen now))
              (area (plist-get (plist-get result :activity) :area))
              ((or (plist-get area :direct)
                   (not (emacsvox-terminal--alternate-command-row origin screen area)))))
    result))

(defun emacsvox-terminal--tracked-result (screen)
  "Check SCREEN against the original action, even before a second key."
  (when-let* ((action (emacsvox-terminal--tracked-action))
              (now (float-time))
              ((or (eq (plist-get action :timeout) 'reply)
                   (< now (plist-get action :deadline))))
              (before (plist-get action :before))
              (result (if (eq (plist-get before :kind) 'shell)
                          (emacsvox-terminal--shell-return before screen)
                        (or (when-let* ((method (emacsvox-terminal--reader-property before :resolve)))
                              (funcall method action screen now))
                            (emacsvox-terminal--receive-submission action screen now)))))
    (emacsvox-terminal--child-result action result)))

(defun emacsvox-terminal--accept-reader-view (screen result)
  "Apply a confirmed RESULT to SCREEN and return the current view.
Release the input field when a child takes over or the caller exits."
  (let ((activity (plist-get result :activity))
        (field (plist-get screen :reader-field)))
    (when (and field (or activity (plist-get field :exit)))
      (setq screen (emacsvox-terminal--refine-view :reader-field nil)))
    (if activity (emacsvox-terminal--refine-view :activity activity) screen)))

(defun emacsvox-terminal--accept-pending-activity (screen)
  "Keep a confirmed display when the next key precedes speech on SCREEN."
  (when-let* (((plist-get screen :alternate-screen)) ((emacsvox-terminal--tracked-action))
              ((not (plist-get screen :activity))) ((emacsvox-terminal--automatic-eligible-p))
              (result (emacsvox-terminal--tracked-result screen)) ((plist-get result :activity)))
    (emacsvox-terminal--accept-reader-view screen result)))

(defun emacsvox-terminal--track-activity (old new)
  "Check every redraw from OLD to NEW against the active reader and its key."
  ;; An echo may first show the full command after Return.  Keep the
  ;; delivered action and its original deadline when a reader recognises it.
  (when-let* ((pending emacsvox-terminal--activity-action)
              ((eq (plist-get pending :operation) 'launch))
              (origin (plist-get pending :origin))
              (plan (emacsvox-terminal--reader-first :after-echo origin new)))
    (emacsvox-terminal--record-action-evidence pending plan))
  (let* ((action (emacsvox-terminal--tracked-action))
         (context (or (plist-get action :before) (plist-get old :activity)
                      (plist-get old :reader-hint) (plist-get old :reader-field)))
         (track (emacsvox-terminal--reader-property context :track))
         (change (and track (funcall track old new action (float-time) emacsvox-terminal--navigation-timeout))))
    (when (plist-get change :cancel) (emacsvox-terminal--cancel-activity-action))
    (when-let* ((evidence (plist-get change :evidence)))
      (emacsvox-terminal--record-action-evidence action evidence))
    (when-let* ((activity (plist-get change :activity)))
      (setq new (plist-put new :activity (emacsvox-terminal--continue-child old new activity))))
    (dolist (key '(:reader-hint :reader-field))
      (when-let* ((value (plist-get change key)))
        (setq new (plist-put new key value))))
    (when-let* (((not context))
                ((or (null old) (eq old new) (plist-get old :mux-control)))
                ((not (or emacsvox-terminal--paste-echo emacsvox-terminal--secure-input-active-p
                          (emacsvox-terminal--protected-row-p))))
                (field (emacsvox-terminal--reader-first :recover-field new)))
      (setq new (plist-put new :reader-field field)))
    new))

(defun emacsvox-terminal--settled-reply (screen)
  "Check SCREEN for a shell reply, including an unsuccessful launch."
  (let* ((action (emacsvox-terminal--tracked-action))
         (origin (plist-get action :origin))
         (launch (and (eq (plist-get action :operation) 'open)
                      (plist-get origin :alternate-screen) origin))
         (reply (emacsvox-terminal--alternate-reply screen launch (not (emacsvox-terminal--running-eligible-p)))))
    (when (and launch reply) (emacsvox-terminal--cancel-activity-action))
    reply))

(defun emacsvox-terminal--activity-output-p (activity)
  "Whether ACTIVITY may present automatic results in this terminal."
  (and (or (plist-get activity :direct)
           (emacsvox-terminal--alternate-feedback-p emacsvox-terminal--alternate-screen-output (plist-get activity :area)))
       (not (eq emacsvox-eat-verbosity 'terse))))

(defun emacsvox-terminal--selection-since (screen)
  "Return the start of a stable selection awaiting feedback in SCREEN."
  (when emacsvox-terminal--activity-action
    (emacsvox-terminal--stable-selection-since
     emacsvox-terminal--activity-action (emacsvox-terminal--capturing-activity screen))))

(defun emacsvox-terminal--activity-key (activity event action direction count)
  "Classify COUNT copies of EVENT with ACTION and DIRECTION in ACTIVITY."
  (let* ((method (emacsvox-terminal--reader-property activity :key))
         (operation (and method (funcall method activity event action direction)))
         (navigation (memq operation '(move cancel))))
    ;; Sending can run timers. Stop the old result before it can interrupt
    ;; this key, but defer the new action until delivery succeeds.
    (emacsvox-terminal--cancel-activity-action)
    ;; After line review, sending the first arrow can restore the live
    ;; cursor. Check navigation on delivery. Field edits need live input
    ;; before the key so we can compare the field with its previous value.
    (when (and operation (or navigation (emacsvox-terminal--following-live-p)))
      (emacsvox-terminal--stage-input
       (lambda ()
         (when (or (not navigation)
                   (and (not emacsvox-terminal--secure-input-active-p)
                        (emacsvox-terminal--automatic-eligible-p)))
           (emacsvox-terminal--begin-activity-action activity operation :edit action :count count)))
       nil
       (when-let* ((navigation) (token (plist-get activity :selection-token)))
         (lambda ()
           (and (not emacsvox-terminal--interaction-interrupted)
                (eq token (plist-get (emacsvox-terminal--capturing-activity emacsvox-terminal--screen-snapshot)
                                     :selection-token))))))
      operation)))

(defun emacsvox-terminal--commit-submission (screen prompt input &optional echo-pending)
  "Begin the reply to a delivered command in SCREEN.
PROMPT identifies a clear.  Visible INPUT can suggest an application.
ECHO-PENDING means the terminal may still be drawing that input."
  (emacsvox-terminal--clear-program)
  (let ((alternate (plist-get screen :alternate-screen))
        (plan (unless (or prompt emacsvox-terminal--submitted-paste emacsvox-terminal--paste-echo)
                (emacsvox-terminal--reader-first :launch screen input))))
    (cond
     (prompt (emacsvox-terminal--expect-shell-reply screen prompt))
     (plan
      ;; An adapter may identify the primary shell prompt directly.
      (when-let* ((alternate) ((eq (plist-get plan :operation) 'open))
                  (input) (caller (emacsvox-terminal--alternate-prompt screen input)))
        (setq plan (plist-put plan :return-to
                              (list :kind 'shell :area (emacsvox-terminal--application-area screen)
                                    :prompt caller))))
      (emacsvox-terminal--start-reader-plan plan))
     (t
      (unless (or emacsvox-terminal--submitted-paste emacsvox-terminal--paste-echo)
        (emacsvox-terminal--remember-caller screen echo-pending))
      (when alternate (emacsvox-terminal--expect-shell-reply screen))))))

(defun emacsvox-terminal--remember-caller (screen echo-pending)
  "Remember a possible shell caller on SCREEN.
With ECHO-PENDING keep the redacted view until the command can be checked."
  (let ((parent (emacsvox-terminal--calling-shell screen)))
    (when (or parent (and echo-pending (emacsvox-terminal--alternate-prompt screen)))
      (emacsvox-terminal--start-reader-plan
       (list :operation 'launch :timeout 'completion :origin (and echo-pending screen)
             :track nil :follow-reply nil
             :before (list :area (emacsvox-terminal--application-area screen) :parent parent
                           :direct (not (plist-get screen :alternate-screen))))))))

(defun emacsvox-terminal--note-launch-output (screen)
  "Mark the command as running after completed lines on SCREEN.
Keep its caller and original deadline in case a control opens next."
  (when-let* ((action emacsvox-terminal--activity-action)
              ((eq (plist-get action :operation) 'launch))
              (launch (plist-get action :before)))
    (emacsvox-terminal--record-action-evidence
     action (list :streaming t :before (emacsvox-terminal--launch-after-output launch screen)))))

(defun emacsvox-terminal--field-candidate (old new activity operation)
  "Ask ACTIVITY where a cancel OPERATION can restore a prompt over OLD in NEW."
  (when-let* (((eq operation 'cancel))
              (prompt (plist-get (plist-get activity :parent) :prompt))
              (method (emacsvox-terminal--reader-property activity :resume-offset))
              (row (plist-get new :cursor-row))
              (line (nth row (plist-get new :rows)))
              (cut (funcall method activity old row line)))
    (cons cut prompt)))

(defun emacsvox-terminal--activity-box (old new activity operation)
  "Find cells that may remain covered after OPERATION in ACTIVITY."
  (when (plist-get new :alternate-screen)
    (or (when-let* ((method (emacsvox-terminal--reader-property activity :covered-rows)))
          (funcall method old new activity operation))
        (plist-get old :covered-rows))))

(defun emacsvox-terminal--open-control (activity entry previous-id)
  "Wait for a first result from ACTIVITY after possible screen ENTRY.
PREVIOUS-ID can suppress a repeated reading when review closes."
  (when (and (not (or emacsvox-terminal--interaction-interrupted
                      (emacsvox-terminal--paste-input-p)))
             (emacsvox-terminal--activity-output-p activity))
    (emacsvox-terminal--begin-activity-action activity 'open :entry entry :previous-selection previous-id)))

(defun emacsvox-terminal--apply-control-transition (screen change)
  "Apply CHANGE once and return SCREEN with its recognised control."
  (let ((activity (plist-get change :activity))
        (entry (plist-get emacsvox-terminal--activity-action :entry)))
    (when activity (emacsvox-terminal--cancel-submission))
    (when (plist-get change :cancel) (emacsvox-terminal--cancel-activity-action))
    (when (plist-get change :open)
      (emacsvox-terminal--open-control activity entry (plist-get change :previous-selection)))
    (when-let* ((hint (plist-get change :hint)))
      (setq screen (plist-put screen :reader-hint hint)))
    (cond
     (activity
      (when (plist-get screen :reader-field)
        (setq screen (plist-put screen :reader-field nil)))
      (plist-put screen :activity activity))
     ((plist-get change :exit) (plist-put screen :activity-exit t))
     (t screen))))

(defun emacsvox-terminal--interruption-detail (boundary response &optional report output)
  "Identify the pending RESPONSE, REPORT or OUTPUT lost at BOUNDARY.
Readers may name an application action but cannot change expiry policy."
  (when-let* ((subject (emacsvox-terminal--interruption-subject
                        boundary response (emacsvox-terminal--decision-reason) report output)))
    (let ((label (and (eq subject 'application)
                      (plist-get emacsvox-terminal--activity-action :interruption))))
      (cons boundary (if (and label (symbolp label)) label subject)))))

(defun emacsvox-terminal--expire-activity (group)
  "Release the application action belonging to GROUP.
A caller hint has already produced output.  Only an unanswered action
or an explicit block should prevent speech on the next redraw."
  (pcase-exhaustive group
    ('block (emacsvox-terminal--interrupt-activity-action 'force))
    ('activity
     (when-let* ((detail (emacsvox-terminal--interruption-detail
                          'resize (emacsvox-terminal--pending-response
                                   emacsvox-terminal--activity-action nil nil nil))))
       (emacsvox-terminal--diagnose-output 'discarded 'interrupted detail))
     (emacsvox-terminal--interrupt-activity-action))
    ('caller (when emacsvox-terminal--activity-action
               (emacsvox-terminal--cancel-activity-action)))))

(defun emacsvox-terminal--observe-activity (old new eligible)
  "Return NEW with the recognised activity after OLD.
ELIGIBLE permits starting an opening announcement. The application
continues to own its display when automatic feedback is disabled."
  (let* ((now (float-time))
         (history (emacsvox-terminal--control-history
                   old new (emacsvox-terminal--capturing-activity old)
                   emacsvox-terminal--activity-action now emacsvox-terminal--navigation-timeout))
         (area (plist-get history :area))
         (prior (plist-get history :prior))
         (operation (plist-get history :operation)))
    (dolist (group (plist-get history :interrupt))
      (emacsvox-terminal--expire-activity group))
    (let* ((resumed (and (or prior (plist-get old :shell-start))
                         (emacsvox-terminal--resumed-field
                          old new (emacsvox-terminal--field-candidate old new prior operation))))
           (box (emacsvox-terminal--activity-box old new prior operation))
           (remains (emacsvox-terminal--covered-rows old new box area))
           ;; A command can open a dialogue before it prints its reply.
           (current (unless (or resumed (plist-get new :activity)
                                (and (emacsvox-terminal--tracked-action)
                                     (not (plist-get emacsvox-terminal--activity-action :follow-reply))))
                      (emacsvox-terminal--reader-first
                       :observe new area
                       (list :old old :previous (plist-get history :previous) :operation operation
                             :parent (plist-get (plist-get history :launch) :parent)
                             :box box :remains remains
                             :rendered (unless (plist-get new :alternate-screen)
                                         (emacsvox-terminal--rendered-rows)))))))
      (when resumed (setq new (plist-put new :shell-start resumed)))
      (when-let* ((limits (if current (plist-get current :covered-rows) remains))
                  (width (car (plist-get new :size)))
                  ((seq-some (lambda (cut) (< cut width)) (cdr limits))))
        (setq new (plist-put new :covered-rows limits)))
      (if-let* ((change (emacsvox-terminal--control-transition history current (and eligible now))))
          (emacsvox-terminal--apply-control-transition new change)
        new))))

(defun emacsvox-terminal--control-return-rule (activity screen)
  "Check for a reader restriction or special prompt position on SCREEN."
  (cond
   ((emacsvox-terminal--reader-property activity :prompt-only) 'prompt-only)
   ((when-let* ((method (emacsvox-terminal--reader-property activity :prompt-position))
                (row (plist-get (plist-get activity :parent) :row))
                (end (plist-get screen :cursor-row))
                ((>= row end)))
      (funcall method activity row end))
    'position-confirmed)))

(defun emacsvox-terminal--finish-activity-return (screen)
  "Check the original action and caller at speech time, after SCREEN settles."
  (when-let* ((action emacsvox-terminal--activity-action)
              (before (plist-get action :before))
              ((emacsvox-terminal--activity-output-p before))
              (reply (emacsvox-terminal--control-return
                      action screen (float-time) (emacsvox-terminal--control-return-rule before screen))))
    (let ((rows (or (plist-get reply :rows)
                    (when-let* ((line (plist-get reply :candidate))
                                (method (emacsvox-terminal--reader-property before :accepted-rows)))
                      (funcall method before line)))))
      (emacsvox-terminal--cancel-activity-action)
      (list :prompt (plist-get reply :prompt) :output (and rows (emacsvox-terminal--bounded-output rows))))))

(defun emacsvox-terminal--control-result (action activity)
  "Resolve ACTION for an application control in ACTIVITY."
  (when-let* ((before (plist-get action :before))
              ((eq (plist-get before :kind) (plist-get activity :kind)))
              (method (emacsvox-terminal--reader-property activity :result)))
    (cond
     ((not (emacsvox-terminal--activity-output-p activity)) '(:outcome quiet))
     ((emacsvox-terminal--selection-outcome action activity))
     ((when-let* ((value (funcall method before activity (plist-get action :operation))))
        (if (and (consp value) (plist-get value :outcome)) value
          (list :outcome 'results
                :results (list (list 'selection (emacsvox-terminal--reader-property activity :reason) value))))))
     (t '(:outcome waiting)))))

(defun emacsvox-terminal--resolve-activity (screen)
  "Resolve a settled SCREEN, consuming only confirmed or quiet actions.
A nil return permits generic feedback.  A waiting result reserves the
change without extending the deadline."
  (when-let* ((action emacsvox-terminal--activity-action)
              (result (if (emacsvox-terminal--tracked-action)
                          (emacsvox-terminal--tracked-result screen)
                        (when (< (float-time) (plist-get action :deadline))
                          (emacsvox-terminal--control-result action (plist-get screen :activity))))))
    (when (memq (plist-get result :outcome) '(results quiet))
      (when (and (plist-get action :follow-reply) (plist-get result :activity))
        (emacsvox-terminal--cancel-submission))
      (emacsvox-terminal--cancel-activity-action))
    result))

(provide 'emacsvox-terminal-activity)
;;; emacsvox-terminal-activity.el ends here
