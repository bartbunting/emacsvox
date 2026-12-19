;;; emacsvox-eat-decision.el --- Choose feedback for settled terminal changes  -*- lexical-binding: t; -*-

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

;; Resolve each settled change once.  A control or profile can claim an
;; update before ordinary editing, screen output and the ready prompt.

;;; Code:

(require 'emacsvox-eat-interaction)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-eat-autospeak)
(defvar emacsvox-eat-verbosity)

(defvar emacsvox-eat--automatic-feedback-allowed-p t
  "Dynamically bound eligibility of automatic feedback in a finished burst.")

(defun emacsvox-eat--prefer-opening-result-p (states diff snapshot)
  "Let an opening result in DIFF and SNAPSHOT explain a single entry in STATES.
If a direct application is still drawing, its existing action owns the
orientation cue until confirmation, cancellation or the original timeout."
  (when (and (equal states '(t)) (not (eq emacsvox-eat-verbosity 'terse)))
    (let* ((action emacsvox-eat--activity-action)
           (direct (plist-get (plist-get action :before) :direct)))
      (cond
       ((and (plist-get (plist-get diff :reader) :results)
             (plist-get (plist-get snapshot :activity) :direct)) t)
       ((and direct
             (or (eq (plist-get action :operation) 'open)
                 (and (eq (plist-get action :operation) 'launch)
                      (string-blank-p (or (plist-get snapshot :text) "")))))
        (emacsvox-eat--record-action-evidence action '(:entry t)))))))

(defun emacsvox-eat--shell-question (snapshot)
  "Commit the answer boundary in SNAPSHOT before describing the question."
  (when-let* (((not (or emacsvox-eat--interaction-interrupted emacsvox-eat--secure-input-active-p
                        emacsvox-eat--submitted-paste)))
              (screen (emacsvox-eat--uncovered-view snapshot))
              (question (emacsvox-eat--alternate-question screen)))
    ;; The shell can time out without another key. A clock refresh must
    ;; not announce the question again.
    (emacsvox-eat--refine-view :reply-question question)
    (emacsvox-eat--expect-shell-reply emacsvox-eat--screen-snapshot)
    (emacsvox-eat--question-text screen question)))

(defun emacsvox-eat--screen-quiesced (diff snapshot)
  "Retain and present the selected terminal DIFF ending at SNAPSHOT."
  (prog1
      (cond
       ((when-let* ((states
                     (emacsvox-eat--alternate-screen-transitions
                      diff snapshot)))
          (emacsvox-eat--cancel-completion 'reset)
          (emacsvox-eat--cancel-deletion)
          (emacsvox-eat--take-input-echo)
          (emacsvox-eat--reset-feedback 'screen)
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
            (plist-get diff :reader))
        (emacsvox-eat--retain-screen-change diff snapshot)
        (when-let* ((emacsvox-eat-autospeak) (emacsvox-eat--automatic-feedback-allowed-p)
                    ((not (eq emacsvox-eat-verbosity 'terse)))
                    ((plist-get (plist-get diff :reader) :with-reply))
                    (text (plist-get diff :collected-output)))
          (emacsvox-eat--present-command-output text nil)))
       ((when-let* ((deletion (plist-get diff :deletion)))
          (emacsvox-eat--present-observed-deletion deletion snapshot))
        (emacsvox-eat--diagnose-output 'presentation-selected 'deletion)
        (emacsvox-eat--retain-screen-change diff snapshot))
       ((emacsvox-eat--finish-completion snapshot))
       ;; A question or status can include text drawn while away. Use only
       ;; the collected continuation until the program replaces that row.
       ((when-let* (((not (or emacsvox-eat--paste-echo emacsvox-eat--paste-ended-at)))
                    (question (or (emacsvox-eat--question-menu-feedback
                                   diff snapshot (emacsvox-eat--earlier-rows snapshot))
                                  (and (not emacsvox-eat--interrupted-row)
                                       (or (emacsvox-eat--question-input-feedback diff snapshot)
                                           (emacsvox-eat--shell-question snapshot))))))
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
       ((when-let* ((row (emacsvox-eat--arrow-scroll-row diff snapshot)))
          (emacsvox-eat--present-scroll-line row))
        (emacsvox-eat--diagnose-output 'presentation-selected 'scroll)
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
      (emacsvox-eat--present-reader-results
       (plist-get (plist-get diff :reader) :results) (plist-get diff :alternate-screen-changed))
      (when-let* ((text (plist-get diff :activity-output)))
        (emacsvox-eat--diagnose-output 'presentation-selected 'collected-output)
        (emacsvox-eat--submit text (emacsvox-eat--facts 'command-output 'command-output-received) 'continuous))
      (emacsvox-eat--present-metadata-change diff snapshot)
      (emacsvox-eat--present-prompt-status diff))))

(defun emacsvox-eat--settle-terminal (snapshot diff prompt)
  "Resolve a live terminal change in SNAPSHOT with DIFF and optional PROMPT.
An activity can own a launch but yield an ordinary reply on the same redraw."
  (when (or (plist-get snapshot :activity) (plist-get snapshot :activity-exit))
    (setq prompt nil)
    (when-let* ((emacsvox-eat--automatic-feedback-allowed-p) (emacsvox-eat-autospeak)
                ((plist-get snapshot :activity-exit))
                (reply (emacsvox-eat--finish-activity-return snapshot)))
      (setq prompt (plist-get reply :prompt)
            diff (plist-put diff :activity-output (plist-get reply :output)))))
  (when (and emacsvox-eat--automatic-feedback-allowed-p emacsvox-eat-autospeak)
    (let* ((result (emacsvox-eat--resolve-activity snapshot))
           (activity (plist-get result :activity))
           (with-reply (plist-get result :with-reply))
           (reply (when (or with-reply (not (eq (plist-get result :outcome) 'results)))
                    (emacsvox-eat--settled-reply (emacsvox-eat--uncovered-view snapshot)))))
      (when reply
        (setq prompt (or prompt (car reply)))
        (when-let* ((output (emacsvox-eat--command-output
                             (cdr reply) (not (or prompt with-reply))
                             (car (plist-get snapshot :size)))))
          (setq diff (plist-put diff :collected-output output))
          (unless (or prompt with-reply) (setq diff (plist-put diff :running-output t)))))
      (when (and result (or with-reply (not reply)))
        (when activity
          (setq snapshot (emacsvox-eat--refine-view :activity activity)))
        (when (plist-get (plist-get snapshot :reader-field) :exit)
          (setq snapshot (emacsvox-eat--refine-view :reader-field nil)))
        (setq diff (plist-put diff :reader result)))))
  (emacsvox-eat--screen-quiesced diff snapshot)
  (when (and prompt emacsvox-eat-autospeak emacsvox-eat--automatic-feedback-allowed-p)
    (emacsvox-eat--present-ready-prompt prompt)))

(defun emacsvox-eat--settle-position (window-origin profile-origin snapshot diff mux-request)
  "Orient the listener in SNAPSHOT after a move from WINDOW-ORIGIN.
Use PROFILE-ORIGIN for a reader change and compare DIFF with MUX-REQUEST."
  ;; Only orient the listener.  A redraw of the destination
  ;; cannot be a reply from the shell or editor we left.
  (when-let* ((emacsvox-eat-autospeak) (emacsvox-eat--automatic-feedback-allowed-p)
              (emacsvox-eat--alternate-screen-output)
              (change (emacsvox-eat--mux-feedback
                       window-origin snapshot emacsvox-eat--outer-screen
                       (plist-get diff :unchanged) mux-request emacsvox-eat--update-serial)))
    (emacsvox-eat--diagnose-output 'presentation-selected (car change))
    (emacsvox-eat--keep-opening-hint mux-request (car change))
    (if (characterp (cadr change))
        (progn
          (when (nth 2 change) (emacsvox-icon (nth 2 change)))
          (emacsvox-speak-this-char (cadr change)))
      (emacsvox-eat--submit
       (emacsvox-eat--position-text change profile-origin snapshot)
       (emacsvox-eat--facts 'command-output 'focus-entered 'output-navigation)
       'navigation (nth 2 change) 'replaceable (emacsvox-eat--terminal-delivery-key 'focus)))))

(defun emacsvox-eat--settled-movement (baseline snapshot diff navigation deletion)
  "Add confirmed NAVIGATION and DELETION from BASELINE to SNAPSHOT to DIFF."
  (when (and (emacsvox-eat--navigation-intent-current-p navigation)
             (not (plist-get navigation :ambiguous)))
    (when (emacsvox-eat--alternate-editing-p)
      (setq diff (plist-put diff :alternate-editing t))
      (when (emacsvox-eat--status-refresh-p baseline snapshot 'allow-motion)
        (setq diff (plist-put diff :status-refresh t)))
      (when-let* (((not emacsvox-eat--alternate-multiline-input-p))
                  (start (emacsvox-eat--alternate-history-start baseline snapshot navigation)))
        (setq diff (plist-put diff :history-start start))))
    (when-let* ((focus
                 (emacsvox-eat--likely-focus-change
                  baseline snapshot diff navigation)))
      (setq diff (plist-put diff :likely-focus focus)))
    (setq diff (plist-put diff :navigation navigation)))
  (when (and (emacsvox-eat--deletion-intent-current-p deletion)
             (plist-get deletion :transported)
             (not (emacsvox-eat--status-refresh-p (plist-get deletion :screen) snapshot)))
    (setq diff (plist-put diff :deletion deletion)))
  diff)

(defun emacsvox-eat--settle-profile (baseline snapshot diff prompt live entering)
  "Apply the active profile to the DIFF from BASELINE to SNAPSHOT.
PROMPT can confirm an exit.  LIVE permits speech.  ENTERING marks a
new profile with no delivered key yet."
  (let ((automatic (and live emacsvox-eat-autospeak emacsvox-eat--automatic-feedback-allowed-p)))
    (unless live (emacsvox-eat--profile-call :reset))
    (emacsvox-eat--retain-screen-change diff snapshot)
    (cond
     (entering
      (when (and automatic (not emacsvox-eat--interaction-interrupted))
        (let ((question (emacsvox-eat--profile-call :entry snapshot))
              (name (plist-get (emacsvox-eat--profile-reader) :name)))
          (when question (emacsvox-eat--retain-status question))
          (emacsvox-eat--diagnose-output 'presentation-selected 'editor)
          (emacsvox-eat--submit (if question (concat name ". " question) name)
                   (emacsvox-eat--facts 'command-interaction 'state-changed)
                   'state-change (if question 'ask-short-question 'open-object)))))
     ((or emacsvox-eat--profile-suspended emacsvox-eat--interaction-interrupted))
     ((and live (emacsvox-eat--profile-returned-p snapshot prompt))
      (emacsvox-eat--leave-application)
      (when (or (plist-get diff :user-input) automatic)
        (emacsvox-eat--submit "Terminal profile" (emacsvox-eat--facts 'command-interaction 'state-changed)
                 'state-change))
      (when (and prompt automatic) (emacsvox-eat--present-ready-prompt prompt)))
     (t
      (when-let* ((result (emacsvox-eat--profile-call :resolve baseline snapshot diff automatic)))
        (emacsvox-eat--profile-call :present result snapshot diff))))))

(defun emacsvox-eat--settle-update (burst)
  "Select a response to the completed BURST after releasing the scheduler.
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
         (emacsvox-eat--automatic-feedback-allowed-p (plist-get burst :automatic)))
    (when (and diff (not emacsvox-eat--interpretation-paused) (emacsvox-eat--foreground-p))
      (setq diff (plist-put diff :user-input (not (null user-input-p))))
      (setq diff (append (cdr rendered) diff))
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
      (setq diff (emacsvox-eat--settled-movement baseline snapshot diff
                                                 (plist-get burst :navigation) (plist-get burst :deletion)))
      (let ((live (if terminal-exiting-p (plist-get burst :live) (emacsvox-eat--following-live-p))))
        (cond
         ((and live window-origin (not terminal-exiting-p) (not alternate-screen-transitions))
          (emacsvox-eat--settle-position window-origin profile-origin snapshot diff mux-request))
         ((and (emacsvox-eat--profile-reader)
               (or profile-origin (null alternate-screen-transitions)
                   (not (plist-get snapshot :alternate-screen))
                   (plist-get (emacsvox-eat--profile-evidence) :resuming)))
          (emacsvox-eat--settle-profile baseline snapshot diff prompt live
                           (and live (eq profile-origin 'terminal)
                                (not (plist-get (emacsvox-eat--profile-evidence) :input)))))
         (live (emacsvox-eat--settle-terminal snapshot diff prompt))
         (t
          (emacsvox-eat--retain-screen-change diff snapshot)
          (emacsvox-eat--diagnose-output 'retained 'reviewing-scrollback)))))))

(provide 'emacsvox-eat-decision)
;;; emacsvox-eat-decision.el ends here
