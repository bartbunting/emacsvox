;;; emacsvox-terminal-decision.el --- Choose feedback for settled terminal changes  -*- lexical-binding: t; -*-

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

;; Resolve each settled change once.  A control or profile can claim an
;; update before ordinary editing, screen output and the ready prompt.
;; Pass the chosen kind, fixed reason, optional value and any cancellation
;; to speech. Resolve later responses only after applying the earlier ones.

;;; Code:

(require 'emacsvox-terminal-delivery)
(require 'emacsvox-terminal-priority)
(require 'emacsvox-terminal-menu)
(require 'emacsvox-terminal-movement)
(require 'emacsvox-terminal-completion)
(require 'emacsvox-terminal-completion-change)
(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-regions)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-eat-autospeak)
(defvar emacsvox-eat-verbosity)
(defvar emacsvox-eat-prompt-feedback)

(defvar emacsvox-terminal--automatic-feedback-allowed-p t
  "Dynamically bound eligibility of automatic feedback in a finished burst.")

(defun emacsvox-terminal--finish-deferred-entry ()
  "Recheck eligibility after a launch expires without an opening result.
Keep the recorded expiry reason when reporting the screen transition."
  (when (and (eq emacsvox-eat-application-profile 'terminal)
             (not emacsvox-terminal--secure-input-active-p)
             (not emacsvox-terminal--interaction-interrupted)
             (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)
             (emacsvox-terminal--automatic-eligible-p))
    (emacsvox-terminal--deliver-response '(transition nil (t)))))

(defun emacsvox-terminal--prefer-opening-result-p (states diff snapshot)
  "Let an opening result in DIFF and SNAPSHOT explain a single entry in STATES.
If a direct application is still drawing, its existing action owns the
orientation cue until confirmation, cancellation or the original timeout."
  (when (and (equal states '(t)) (not (eq emacsvox-eat-verbosity 'terse)))
    (let* ((action emacsvox-terminal--activity-action)
           (direct (plist-get (plist-get action :before) :direct)))
      (cond
       ((and (plist-get (plist-get diff :reader) :results)
             (plist-get (plist-get snapshot :activity) :direct)) t)
       ((and direct
             (or (eq (plist-get action :operation) 'open)
                 (and (eq (plist-get action :operation) 'launch)
                      (string-blank-p (or (plist-get snapshot :text) "")))))
        (emacsvox-terminal--defer-activity-entry action #'emacsvox-terminal--finish-deferred-entry))))))

(defun emacsvox-terminal--shell-question (diff snapshot)
  "Confirm the unanswered field in DIFF and SNAPSHOT before speaking.
The main screen has already collected the explanation.  In a pane,
commit the answer boundary before allowing further shell output."
  (unless (or emacsvox-terminal--interaction-interrupted emacsvox-terminal--secure-input-active-p
              emacsvox-terminal--submitted-paste)
    (if-let* ((field (plist-get diff :shell-question)))
        (emacsvox-terminal--record-question (plist-get diff :collected-output) field)
      (when-let* ((screen (emacsvox-terminal--uncovered-view snapshot))
                  (question (emacsvox-terminal--alternate-question screen)))
        (emacsvox-terminal--refine-view :reply-question question)
        (emacsvox-terminal--expect-shell-reply emacsvox-terminal--screen-snapshot)
        (emacsvox-terminal--record-question (emacsvox-terminal--question-text screen question))))))

(defun emacsvox-terminal--ordinary-response (diff snapshot)
  "Return (METER . RESPONSE) for ordinary output in DIFF at SNAPSHOT.
Keep every completed line, including lines above a changing meter."
  (pcase-let* ((eligible (and emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p))
               (`(,output ,status ,meter) (emacsvox-terminal--ordinary-evidence diff snapshot eligible))
               (policy (cond ((not emacsvox-eat-autospeak) 'autospeak-off)
                             ((not eligible) 'burst-ineligible)
                             (t emacsvox-eat-verbosity)))
               (owner (emacsvox-terminal--ordinary-owner diff output status meter policy)))
    (when emacsvox-terminal--recording
      (emacsvox-terminal--record-event 'output owner diff output status meter policy))
    (cons meter
          (pcase owner
            ('status (list 'status 'status status))
            ('command (list 'command 'collected-output
                            (cons output (plist-get diff :running-output))))
            ('screen (if-let* ((rows (emacsvox-terminal--complete-output-rows diff snapshot)))
                         (list 'screen 'screen-output rows)
                       '(retained no-ordinary-output)))
            (_ (list 'retained owner))))))

(defun emacsvox-terminal--prompt-response (text)
  "Choose the ready announcement for TEXT once, including explicit silence."
  (pcase emacsvox-eat-prompt-feedback
    ('silent '(retained prompt-silent))
    ('text (unless (string-empty-p text) (list 'prompt 'prompt-text text)))
    ('earcon '(prompt prompt-cue))))

(defun emacsvox-terminal--reader-response (result entering)
  "Choose feedback for one reader RESULT, orienting on ENTERING."
  (pcase-let ((`(,type ,reason ,value) result))
    (cond
     ((eq type 'prompt) (emacsvox-terminal--prompt-response value))
     ((eq type 'line) result)
     ((eq emacsvox-eat-verbosity 'terse) nil)
     ((eq type 'output)
      (when-let* ((content (emacsvox-terminal--command-output value)))
        (list 'command reason (cons content nil))))
     ((memq type '(rows selection))
      (list type reason (cons value entering))))))

(defun emacsvox-terminal--transition-response (states diff snapshot request)
  "Resolve alternate screen STATES in DIFF at SNAPSHOT after any mux REQUEST."
  (emacsvox-terminal--cancel-completion 'reset)
  (emacsvox-terminal--cancel-deletion)
  (emacsvox-terminal--take-input-echo)
  (emacsvox-terminal--reset-feedback 'screen)
  (emacsvox-terminal--retain-screen-change diff snapshot)
  (when (and emacsvox-eat-autospeak (not emacsvox-terminal--interaction-interrupted)
             emacsvox-terminal--automatic-feedback-allowed-p
             (not (emacsvox-terminal--prefer-opening-result-p states diff snapshot)))
    (if-let* ((request) (emacsvox-terminal--alternate-screen-output)
              (exit (emacsvox-terminal--mux-exit snapshot request states)))
        (list 'exit 'screen-transition exit)
      (list 'transition 'screen-transition states))))

(defun emacsvox-terminal--completion-response (snapshot)
  "Resolve Tab at SNAPSHOT against the original prompt across partial redraws."
  (when-let* ((old (emacsvox-terminal--current-completion-screen))
              ((or (not (plist-get old :alternate-screen)) (emacsvox-terminal--alternate-editing-p)))
              (change (emacsvox-terminal--completion-change old snapshot)))
    (emacsvox-terminal--retain-screen-change (plist-get change :diff) snapshot)
    (if-let* ((output (plist-get change :candidates)))
        (list 'candidates 'completion (emacsvox-terminal--accept-completion-output output))
      (emacsvox-terminal--cancel-completion 'reset)
      (list 'inline 'completion (plist-get change :text)))))

(defun emacsvox-terminal--question-response (diff snapshot automatic progress)
  "Respond to a question in DIFF at SNAPSHOT, accounting for pending PROGRESS.
When AUTOMATIC is off, retain the question for explicit review."
  ;; A continuation can share a line with material drawn in the background.
  (when-let* (((not (emacsvox-terminal--paste-input-p)))
              (question (or (emacsvox-terminal--question-menu-feedback
                             diff snapshot (emacsvox-terminal--earlier-rows snapshot))
                            (and (not emacsvox-terminal--interrupted-row)
                                 (or (emacsvox-terminal--question-input-feedback diff snapshot)
                                     (emacsvox-terminal--shell-question diff snapshot))))))
    (emacsvox-terminal--retain-screen-change diff snapshot)
    (cond ((not automatic) '(silent))
          ((eq question 'earlier-menu) '(retained automatic-feedback-boundary))
          (t (list 'question 'question question
                   (and progress (not emacsvox-terminal--program-timer)
                        '(question . progress)))))))

(defun emacsvox-terminal--activity-response (diff snapshot automatic)
  "Preserve the reader's claim to SNAPSHOT and any accompanying reply in DIFF.
Only AUTOMATIC speech at normal or higher detail can read the reply."
  (let ((reader (plist-get diff :reader)))
    (when (or reader (plist-get snapshot :activity) (plist-get snapshot :activity-exit))
      (emacsvox-terminal--retain-screen-change diff snapshot)
      (if-let* ((automatic) ((not (eq emacsvox-eat-verbosity 'terse)))
                ((plist-get reader :with-reply))
                (text (plist-get diff :collected-output)))
          (list 'command nil (cons text nil))
        '(silent)))))

(defun emacsvox-terminal--probe-screen (probe)
  "Try PROBE in priority order, recording only the categories actually tried."
  (if (not emacsvox-terminal--recording)
      (emacsvox-terminal--first-screen-response probe)
    (let (tried claim)
      (prog1
          (emacsvox-terminal--first-screen-response
           (lambda (kind)
             (push kind tried)
             (when-let* ((answer (funcall probe kind)))
               (setq claim kind)
               answer)))
        (emacsvox-terminal--record-event 'probes (nreverse tried) claim)))))

(defun emacsvox-terminal--screen-response (diff snapshot burst)
  "Resolve DIFF at SNAPSHOT, consulting BURST only for the current candidate."
  (let ((automatic (and emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p)))
    (emacsvox-terminal--probe-screen
     (lambda (candidate)
       (pcase candidate
         ('transition
          (when-let* ((states (emacsvox-terminal--alternate-screen-transitions diff snapshot)))
            (or (emacsvox-terminal--transition-response states diff snapshot (plist-get burst :mux))
                '(silent))))
         ('reader (emacsvox-terminal--activity-response diff snapshot automatic))
         ('deletion
          (when-let* ((deletion (plist-get burst :deletion)))
            (emacsvox-terminal--deletion-response deletion snapshot)))
         ('completion (emacsvox-terminal--completion-response snapshot))
         ('question
          (emacsvox-terminal--question-response
           diff snapshot automatic (eq (emacsvox-terminal--pending-report) 'progress)))
         ('focus
          (when (plist-get diff :likely-focus)
            (emacsvox-terminal--retain-screen-change diff snapshot)
            (if-let* ((focus (emacsvox-terminal--claim-focus)))
                (list 'focus 'focus focus)
              '(silent))))
         ('scroll
          (when-let* ((row (emacsvox-terminal--arrow-scroll-row
                            diff snapshot emacsvox-terminal--alternate-screen-output)))
            (list 'scroll 'scroll row)))
         ('movement
          (when-let* ((text (emacsvox-terminal--main-screen-navigation-text diff snapshot)))
            (emacsvox-terminal--retain-screen-change diff snapshot)
            (list 'movement 'input-movement text)))
         ('pending
          (when (emacsvox-terminal--completion-current-p)
            (emacsvox-terminal--retain-screen-change diff snapshot)
            '(retained completion-pending))))))))

(defun emacsvox-terminal--screen-quiesced (diff snapshot &optional burst)
  "Deliver responses to DIFF at SNAPSHOT and return live progress.
Keep pending input from BURST out of the change retained for review."
  (let ((response (emacsvox-terminal--screen-response diff snapshot burst))
        progress)
    (unless response
      (emacsvox-terminal--retain-screen-change diff snapshot)
      (let ((ordinary (emacsvox-terminal--ordinary-response diff snapshot)))
        (setq progress (car ordinary) response (cdr ordinary)))
      ;; A pane can confirm completed lines above the unfinished cursor row.
      (when (and (eq (car response) 'command)
                 (or (plist-get diff :running-output)
                     (not (plist-get diff :unfinished-output-only))))
        (emacsvox-terminal--note-launch-output snapshot)))
    (emacsvox-terminal--deliver-response response diff snapshot)
    (when (and emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p)
      (let ((entering (plist-get diff :alternate-screen-changed)))
        (dolist (item (plist-get (plist-get diff :reader) :results))
          (emacsvox-terminal--deliver-response (emacsvox-terminal--reader-response item entering))
          (setq entering nil)))
      (when-let* ((text (plist-get diff :activity-output)))
        (emacsvox-terminal--deliver-response (list 'reply 'collected-output text)))
      (emacsvox-terminal--deliver-response '(metadata) diff snapshot))
    ;; A reserved meter can move down as the shell prints more lines.
    ;; Retire the old row only after looking for its replacement.
    (unless progress (emacsvox-terminal--check-meter (plist-get snapshot :rows)))
    progress))

(defun emacsvox-terminal--region-response (burst)
  "Select a region response for automatic output in BURST.
Use the full display, even for a change in another pane.  Leave key
feedback, pane moves and screen transitions to their usual readers."
  (when (and (emacsvox-terminal--monitoring-regions-p)
             emacsvox-terminal--automatic-feedback-allowed-p emacsvox-eat-autospeak
             (not (plist-get burst :input)) (not (plist-get burst :mux))
             (not (plist-get burst :transitions)) (not (plist-get burst :window-origin)))
    (let ((screen (emacsvox-terminal--retained-display)))
      (cond
       ((eq emacsvox-eat-verbosity 'terse) '(retained terse))
       ((and (plist-get screen :alternate-screen) (not emacsvox-terminal--alternate-screen-output))
        '(retained alternate-output-off))
       (t
        (if-let* ((rows (emacsvox-terminal--region-changes (plist-get burst :region-baseline) screen))
                  (content (emacsvox-terminal--bounded-output rows)))
            (list 'command 'region-output (cons content t))
          '(retained region-filtered)))))))

(defun emacsvox-terminal--settle-terminal (burst diff)
  "Resolve a live terminal BURST and its rendered DIFF.
An activity can own a launch but yield an ordinary reply on the same redraw."
  (let ((snapshot (plist-get burst :snapshot))
        (prompt (car (plist-get burst :rendered))))
    (when (or (plist-get snapshot :activity) (plist-get snapshot :activity-exit))
      (setq prompt nil)
      (when-let* ((emacsvox-terminal--automatic-feedback-allowed-p) (emacsvox-eat-autospeak)
                  ((plist-get snapshot :activity-exit))
                  (reply (emacsvox-terminal--finish-activity-return snapshot)))
        (setq prompt (plist-get reply :prompt)
              diff (plist-put diff :activity-output (plist-get reply :output)))))
    (when (and emacsvox-terminal--automatic-feedback-allowed-p emacsvox-eat-autospeak)
      (let* ((result (emacsvox-terminal--resolve-activity snapshot))
             (priority (emacsvox-terminal--reply-priority result))
             (with-reply (eq priority 'both))
             (reply (unless (eq priority 'reader)
                      (emacsvox-terminal--settled-reply (emacsvox-terminal--uncovered-view snapshot)))))
        (when emacsvox-terminal--recording
          (emacsvox-terminal--record-event 'reply priority result))
        (when reply
          (setq prompt (or prompt (car reply)))
          (when-let* ((output (emacsvox-terminal--command-output
                               (cdr reply) (not (or prompt with-reply))
                               (car (plist-get snapshot :size)))))
            (setq diff (plist-put diff :collected-output output))
            (unless (or prompt with-reply) (setq diff (plist-put diff :running-output t)))))
        (when (and result (or with-reply (not reply)))
          (setq prompt (emacsvox-terminal--remaining-prompt prompt result)
                snapshot (emacsvox-terminal--accept-reader-view snapshot result)
                diff (plist-put diff :reader result)))))
    (let ((region (emacsvox-terminal--region-response burst)))
      (prog1
          (if region
              (progn
                (emacsvox-terminal--retain-screen-change diff snapshot)
                (emacsvox-terminal--deliver-response region)
                nil)
            (emacsvox-terminal--screen-quiesced diff snapshot burst))
        ;; A pane can return its last progress row with the prompt.  Keep the
        ;; reading until the output reader has excluded that row from speech.
        (when prompt (emacsvox-terminal--returned-to-shell))
        (when (and (not region) prompt emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p)
          (emacsvox-terminal--deliver-response (emacsvox-terminal--prompt-response prompt)))))))

(defun emacsvox-terminal--position-response (window-origin profile-origin snapshot diff mux-request)
  "Orient the listener in SNAPSHOT after a move from WINDOW-ORIGIN.
Use PROFILE-ORIGIN for a reader change and compare DIFF with MUX-REQUEST."
  ;; Only orient the listener.  A redraw of the destination
  ;; cannot be a reply from the shell or editor we left.
  (when-let* ((emacsvox-eat-autospeak) (emacsvox-terminal--automatic-feedback-allowed-p)
              (emacsvox-terminal--alternate-screen-output)
              (change (emacsvox-terminal--mux-feedback
                       window-origin snapshot emacsvox-terminal--outer-screen
                       (plist-get diff :unchanged) mux-request emacsvox-terminal--update-serial)))
    (emacsvox-terminal--keep-opening-hint
     (emacsvox-terminal--mux-opening-hint mux-request (car change)))
    (list 'position (car change)
          (list (if (characterp (cadr change)) (cadr change)
                  (emacsvox-terminal--position-text change profile-origin snapshot))
                (nth 2 change))
          (when (eq (emacsvox-terminal--decision-reason) 'window-changed)
            (emacsvox-terminal--decision-interruption)))))

(defun emacsvox-terminal--profile-responses (baseline snapshot diff prompt live entering)
  "Choose profile responses to the DIFF from BASELINE to SNAPSHOT.
PROMPT can confirm an exit.  LIVE permits speech.  ENTERING marks a
new profile with no delivered key yet."
  (let ((automatic (and live emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p)))
    (unless live (emacsvox-terminal--profile-call :reset))
    (emacsvox-terminal--retain-screen-change diff snapshot)
    (cond
     (entering
      (when (and automatic (not emacsvox-terminal--interaction-interrupted))
        (let* ((question (emacsvox-terminal--profile-call :entry snapshot))
               (detail (or question (emacsvox-terminal--profile-call :opening snapshot)))
               (name (plist-get (emacsvox-terminal--profile-reader) :name)))
          (when question (emacsvox-terminal--retain-status question))
          (list (list 'profile 'editor
                      (list (if detail (concat name ". " detail) name)
                            (if question 'ask-short-question 'open-object)))))))
     ((or emacsvox-terminal--profile-suspended emacsvox-terminal--interaction-interrupted) nil)
     ((and live (emacsvox-terminal--profile-returned-p snapshot prompt))
      (emacsvox-terminal--leave-application)
      (when (or (plist-get diff :user-input) automatic)
        (cons '(profile nil ("Terminal profile"))
              (when (and prompt automatic)
                (list (emacsvox-terminal--prompt-response prompt))))))
     (t
      (when-let* ((result (emacsvox-terminal--profile-call :resolve baseline snapshot diff automatic)))
        (list (list 'editor nil result)))))))

(defun emacsvox-terminal--settle-update (burst)
  "Select a response to BURST and return any visible progress report.
A process can exit with output still pending.  In that case rely on the
recorded live position instead of consulting the deleted cursor."
  (let* ((diff (plist-get burst :diff))
         (baseline (plist-get burst :baseline))
         (snapshot (plist-get burst :snapshot))
         (rendered (plist-get burst :rendered))
         (prompt (car rendered))
         (window-origin (plist-get burst :window-origin))
         (profile-origin (plist-get burst :profile-origin))
         (mux-request (plist-get burst :mux))
         (alternate-screen-transitions (plist-get burst :transitions))
         (user-input-p (plist-get burst :input))
         (terminal-exiting-p (plist-get burst :exiting))
         (emacsvox-terminal--automatic-feedback-allowed-p (plist-get burst :automatic)))
    (when (and diff (not emacsvox-terminal--interpretation-paused) (emacsvox-terminal--foreground-p))
      (setq diff (plist-put diff :user-input (not (null user-input-p))))
      (setq diff (append (cdr rendered) diff))
      (when alternate-screen-transitions
        (setq diff
              (plist-put
               diff :alternate-screen-transitions
               alternate-screen-transitions)))
      (let* ((live (if terminal-exiting-p (plist-get burst :live) (emacsvox-terminal--following-live-p)))
             (profile (when (emacsvox-terminal--profile-reader)
                        (if (and alternate-screen-transitions
                                 (plist-get (emacsvox-terminal--profile-evidence) :resuming))
                            'resuming 'active)))
             (owner (emacsvox-terminal--update-owner burst live profile))
             (navigation (plist-get burst :navigation)))
        ;; Review retains focus too.  A pane move only needs the destination.
        (when navigation
          (if (eq owner 'position)
              (emacsvox-terminal--check-navigation navigation)
            (setq diff (emacsvox-terminal--settled-navigation baseline snapshot diff navigation))))
        (when emacsvox-terminal--recording (emacsvox-terminal--record-event 'owner owner burst live profile))
        (pcase owner
          ('position
           (emacsvox-terminal--deliver-response
            (emacsvox-terminal--position-response window-origin profile-origin snapshot diff mux-request))
           nil)
          ('profile
           (let ((entering (and live (eq profile-origin 'terminal)
                                (not (plist-get (emacsvox-terminal--profile-evidence) :input)))))
             (dolist (response (emacsvox-terminal--profile-responses
                                baseline snapshot diff prompt live entering))
               (emacsvox-terminal--deliver-response response diff snapshot)))
           nil)
          ('terminal (emacsvox-terminal--settle-terminal burst diff))
          ('review
           (emacsvox-terminal--retain-screen-change diff snapshot)
           (emacsvox-terminal--deliver-response '(retained reviewing-scrollback))
           nil))))))

(provide 'emacsvox-terminal-decision)
;;; emacsvox-terminal-decision.el ends here
