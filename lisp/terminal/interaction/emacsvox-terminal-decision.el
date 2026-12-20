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

;;; Code:

(require 'emacsvox-terminal-interaction)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-eat-autospeak)
(defvar emacsvox-eat-verbosity)

(defvar emacsvox-terminal--automatic-feedback-allowed-p t
  "Dynamically bound eligibility of automatic feedback in a finished burst.")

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
        (emacsvox-terminal--record-action-evidence action '(:entry t)))))))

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

(defun emacsvox-terminal--ordinary-output (diff snapshot)
  "Present ordinary output in DIFF and return live progress from SNAPSHOT.
Keep every completed line, including lines above a changing meter."
  (let* ((eligible (and emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p))
         (fresh (not (or emacsvox-terminal--interrupted-row (plist-get diff :prompt-output))))
         (status (and fresh (emacsvox-terminal--status-row diff snapshot)))
         (meter (and eligible fresh (emacsvox-terminal--running-eligible-p)
                     (not (eq emacsvox-terminal--output-skip-row-p 'protected))
                     (emacsvox-terminal--shell-progress diff (emacsvox-terminal--uncovered-view snapshot) status)))
         (output (plist-get diff :collected-output)))
    (when (and meter output (not (plist-get snapshot :alternate-screen))
               (eql (plist-get meter :row) (plist-get snapshot :cursor-row)))
      (let ((tail (nth (plist-get meter :row) (plist-get snapshot :rows))))
        (cond ((equal output tail) (setq output nil))
              ((string-suffix-p (concat "\n" tail) output)
               (setq output (string-remove-suffix (concat "\n" tail) output))))))
    (cond
     ((not emacsvox-eat-autospeak)
      (emacsvox-terminal--diagnose-output 'retained 'autospeak-off))
     ((not eligible)
      (emacsvox-terminal--diagnose-output 'retained 'burst-ineligible))
     ((eq emacsvox-eat-verbosity 'terse)
      (emacsvox-terminal--diagnose-output 'retained 'terse))
     ((and status (not meter) (or (not output) (plist-get diff :unfinished-output-only)))
      (emacsvox-terminal--diagnose-output 'presentation-selected 'status)
      (emacsvox-terminal--present-status status))
     (output
      (emacsvox-terminal--diagnose-output 'presentation-selected 'collected-output)
      (emacsvox-terminal--present-command-output output (plist-get diff :running-output)))
     ((when-let* (((not (plist-get diff :output-observed)))
                  (rows (emacsvox-terminal--complete-output-rows diff snapshot)))
        (emacsvox-terminal--diagnose-output 'presentation-selected 'screen-output)
        (emacsvox-terminal--present-output-rows rows)
        t))
     (t (emacsvox-terminal--diagnose-output 'retained 'no-ordinary-output)))
    meter))

(defun emacsvox-terminal--screen-quiesced (diff snapshot)
  "Present DIFF ending at SNAPSHOT and return any visible progress report."
  (let (progress)
    (cond
     ((when-let* ((states
                   (emacsvox-terminal--alternate-screen-transitions
                    diff snapshot)))
        (emacsvox-terminal--cancel-completion 'reset)
        (emacsvox-terminal--cancel-deletion)
        (emacsvox-terminal--take-input-echo)
        (emacsvox-terminal--reset-feedback 'screen)
        (emacsvox-terminal--retain-screen-change diff snapshot)
        (when (and emacsvox-eat-autospeak (not emacsvox-terminal--interaction-interrupted)
                   emacsvox-terminal--automatic-feedback-allowed-p
                   (not (emacsvox-terminal--prefer-opening-result-p states diff snapshot)))
          (emacsvox-terminal--diagnose-output 'presentation-selected 'screen-transition)
          (if-let* ((exit (plist-get diff :mux-exit)))
              (emacsvox-terminal--submit
               (car exit) (emacsvox-terminal--facts 'command-interaction 'operation-completed)
               'state-change (cadr exit))
            (emacsvox-terminal--present-alternate-screen-transitions states)))
        t))
     ((or (plist-get snapshot :activity) (plist-get snapshot :activity-exit)
          (plist-get diff :reader))
      (emacsvox-terminal--retain-screen-change diff snapshot)
      (when-let* ((emacsvox-eat-autospeak) (emacsvox-terminal--automatic-feedback-allowed-p)
                  ((not (eq emacsvox-eat-verbosity 'terse)))
                  ((plist-get (plist-get diff :reader) :with-reply))
                  (text (plist-get diff :collected-output)))
        (emacsvox-terminal--present-command-output text nil)))
     ((when-let* ((deletion (plist-get diff :deletion)))
        (emacsvox-terminal--present-observed-deletion deletion snapshot))
      (emacsvox-terminal--diagnose-output 'presentation-selected 'deletion)
      (emacsvox-terminal--retain-screen-change diff snapshot))
     ((emacsvox-terminal--finish-completion snapshot))
     ;; A question or status can include text drawn while away. Use only
     ;; the collected continuation until the program replaces that row.
     ((when-let* (((not (emacsvox-terminal--paste-input-p)))
                  (question (or (emacsvox-terminal--question-menu-feedback
                                 diff snapshot (emacsvox-terminal--earlier-rows snapshot))
                                (and (not emacsvox-terminal--interrupted-row)
                                     (or (emacsvox-terminal--question-input-feedback diff snapshot)
                                         (emacsvox-terminal--shell-question diff snapshot))))))
        (emacsvox-terminal--retain-screen-change diff snapshot)
        (when (and emacsvox-eat-autospeak
                   emacsvox-terminal--automatic-feedback-allowed-p)
          (if (eq question 'earlier-menu)
              (emacsvox-terminal--diagnose-output 'retained 'automatic-feedback-boundary)
            (emacsvox-terminal--diagnose-output 'presentation-selected 'question)
            (emacsvox-terminal--present-question question diff snapshot)))
        t))
     ((when-let* ((focus (plist-get diff :likely-focus)))
        (emacsvox-terminal--retain-screen-change diff snapshot)
        (emacsvox-terminal--present-likely-focus focus)
        t))
     ((when-let* ((row (emacsvox-terminal--arrow-scroll-row diff snapshot)))
        (emacsvox-terminal--present-scroll-line row))
      (emacsvox-terminal--diagnose-output 'presentation-selected 'scroll)
      (emacsvox-terminal--retain-screen-change diff snapshot))
     ((emacsvox-terminal--main-screen-navigation-text diff snapshot)
      (emacsvox-terminal--retain-screen-change diff snapshot)
      (emacsvox-terminal--present-main-screen-navigation diff snapshot)
      t)
     ((emacsvox-terminal--completion-current-p)
      ;; Candidate/help output can pause on a completed row before the peer
      ;; redraws its input.  Retain that partial screen without letting the
      ;; ordinary output path announce it and then repeat it at completion.
      (emacsvox-terminal--retain-screen-change diff snapshot)
      (emacsvox-terminal--diagnose-output 'retained 'completion-pending))
     (t
      (emacsvox-terminal--retain-screen-change diff snapshot)
      (setq progress (emacsvox-terminal--ordinary-output diff snapshot))))
    (when (and emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p)
      (emacsvox-terminal--present-reader-results
       (plist-get (plist-get diff :reader) :results) (plist-get diff :alternate-screen-changed))
      (when-let* ((text (plist-get diff :activity-output)))
        (emacsvox-terminal--diagnose-output 'presentation-selected 'collected-output)
        (emacsvox-terminal--submit text (emacsvox-terminal--facts 'command-output 'command-output-received) 'continuous))
      (emacsvox-terminal--present-metadata-change diff snapshot)
      (emacsvox-terminal--present-prompt-status diff))
    ;; A reserved meter can move down as the shell prints more lines.
    ;; Retire the old row only after looking for its replacement.
    (unless progress (emacsvox-terminal--check-meter (plist-get snapshot :rows)))
    progress))

(defun emacsvox-terminal--settle-terminal (snapshot diff prompt)
  "Resolve a live terminal change in SNAPSHOT with DIFF and optional PROMPT.
An activity can own a launch but yield an ordinary reply on the same redraw."
  (when (or (plist-get snapshot :activity) (plist-get snapshot :activity-exit))
    (setq prompt nil)
    (when-let* ((emacsvox-terminal--automatic-feedback-allowed-p) (emacsvox-eat-autospeak)
                ((plist-get snapshot :activity-exit))
                (reply (emacsvox-terminal--finish-activity-return snapshot)))
      (setq prompt (plist-get reply :prompt)
            diff (plist-put diff :activity-output (plist-get reply :output)))))
  (when (and emacsvox-terminal--automatic-feedback-allowed-p emacsvox-eat-autospeak)
    (let* ((result (emacsvox-terminal--resolve-activity snapshot))
           (with-reply (plist-get result :with-reply))
           (reply (when (or with-reply (not (eq (plist-get result :outcome) 'results)))
                    (emacsvox-terminal--settled-reply (emacsvox-terminal--uncovered-view snapshot)))))
      (when reply
        (setq prompt (or prompt (car reply)))
        (when-let* ((output (emacsvox-terminal--command-output
                             (cdr reply) (not (or prompt with-reply))
                             (car (plist-get snapshot :size)))))
          (setq diff (plist-put diff :collected-output output))
          (unless (or prompt with-reply) (setq diff (plist-put diff :running-output t)))))
      (when (and result (or with-reply (not reply)))
        ;; Shell marks and an interpreter's return can confirm the same
        ;; prompt on one redraw.  The reader already owns that result.
        (when (and prompt
                   (cl-some (lambda (item)
                              (and (eq (car item) 'prompt) (equal (nth 2 item) prompt)))
                            (plist-get result :results)))
          (setq prompt nil))
        (setq snapshot (emacsvox-terminal--accept-reader-view snapshot result)
              diff (plist-put diff :reader result)))))
  (prog1 (emacsvox-terminal--screen-quiesced diff snapshot)
    ;; A pane can return its last progress row with the prompt.  Keep the
    ;; reading until the output reader has excluded that row from speech.
    (when prompt (emacsvox-terminal--returned-to-shell))
    (when (and prompt emacsvox-eat-autospeak emacsvox-terminal--automatic-feedback-allowed-p)
      (emacsvox-terminal--present-ready-prompt prompt))))

(defun emacsvox-terminal--settle-position (window-origin profile-origin snapshot diff mux-request)
  "Orient the listener in SNAPSHOT after a move from WINDOW-ORIGIN.
Use PROFILE-ORIGIN for a reader change and compare DIFF with MUX-REQUEST."
  ;; Only orient the listener.  A redraw of the destination
  ;; cannot be a reply from the shell or editor we left.
  (when-let* ((emacsvox-eat-autospeak) (emacsvox-terminal--automatic-feedback-allowed-p)
              (emacsvox-terminal--alternate-screen-output)
              (change (emacsvox-terminal--mux-feedback
                       window-origin snapshot emacsvox-terminal--outer-screen
                       (plist-get diff :unchanged) mux-request emacsvox-terminal--update-serial)))
    (emacsvox-terminal--diagnose-output 'presentation-selected (car change))
    (emacsvox-terminal--keep-opening-hint mux-request (car change))
    (if (characterp (cadr change))
        (progn
          (when (nth 2 change) (emacsvox-icon (nth 2 change)))
          (emacsvox-speak-this-char (cadr change)))
      (emacsvox-terminal--submit
       (emacsvox-terminal--position-text change profile-origin snapshot)
       (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation)
       'navigation (nth 2 change) 'replaceable (emacsvox-terminal--delivery-key 'focus)))))

(defun emacsvox-terminal--settled-movement (baseline snapshot diff navigation deletion)
  "Add confirmed NAVIGATION and DELETION from BASELINE to SNAPSHOT to DIFF."
  (when (and (emacsvox-terminal--navigation-intent-current-p navigation)
             (not (plist-get navigation :ambiguous)))
    (when (emacsvox-terminal--alternate-editing-p)
      (setq diff (plist-put diff :alternate-editing t))
      (when (emacsvox-terminal--status-refresh-p baseline snapshot 'allow-motion)
        (setq diff (plist-put diff :status-refresh t)))
      (when-let* (((not emacsvox-terminal--alternate-multiline-input-p))
                  (start (emacsvox-terminal--alternate-history-start baseline snapshot navigation)))
        (setq diff (plist-put diff :history-start start))))
    (when-let* ((focus
                 (emacsvox-terminal--likely-focus-change
                  baseline snapshot diff navigation)))
      (setq diff (plist-put diff :likely-focus focus)))
    (setq diff (plist-put diff :navigation navigation)))
  (when (and (emacsvox-terminal--deletion-intent-current-p deletion)
             (plist-get deletion :transported)
             (not (emacsvox-terminal--status-refresh-p (plist-get deletion :screen) snapshot)))
    (setq diff (plist-put diff :deletion deletion)))
  diff)

(defun emacsvox-terminal--settle-profile (baseline snapshot diff prompt live entering)
  "Apply the active profile to the DIFF from BASELINE to SNAPSHOT.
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
          (emacsvox-terminal--diagnose-output 'presentation-selected 'editor)
          (emacsvox-terminal--submit (if detail (concat name ". " detail) name)
                   (emacsvox-terminal--facts 'command-interaction 'state-changed)
                   'state-change (if question 'ask-short-question 'open-object)))))
     ((or emacsvox-terminal--profile-suspended emacsvox-terminal--interaction-interrupted))
     ((and live (emacsvox-terminal--profile-returned-p snapshot prompt))
      (emacsvox-terminal--leave-application)
      (when (or (plist-get diff :user-input) automatic)
        (emacsvox-terminal--submit "Terminal profile" (emacsvox-terminal--facts 'command-interaction 'state-changed)
                 'state-change))
      (when (and prompt automatic) (emacsvox-terminal--present-ready-prompt prompt)))
     (t
      (when-let* ((result (emacsvox-terminal--profile-call :resolve baseline snapshot diff automatic)))
        (emacsvox-terminal--profile-call :present result snapshot diff))))))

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
      (when-let* ((mux-request) (emacsvox-terminal--alternate-screen-output)
                  (exit (emacsvox-terminal--mux-exit snapshot mux-request alternate-screen-transitions)))
        (setq diff (plist-put diff :mux-exit exit)))
      (setq diff (emacsvox-terminal--settled-movement baseline snapshot diff
                                                      (plist-get burst :navigation) (plist-get burst :deletion)))
      (let ((live (if terminal-exiting-p (plist-get burst :live) (emacsvox-terminal--following-live-p))))
        (cond
         ((and live window-origin (not terminal-exiting-p) (not alternate-screen-transitions))
          (emacsvox-terminal--settle-position window-origin profile-origin snapshot diff mux-request)
          nil)
         ((and (emacsvox-terminal--profile-reader)
               (or profile-origin (null alternate-screen-transitions)
                   (not (plist-get snapshot :alternate-screen))
                   (plist-get (emacsvox-terminal--profile-evidence) :resuming)))
          (emacsvox-terminal--settle-profile baseline snapshot diff prompt live
                           (and live (eq profile-origin 'terminal)
                                (not (plist-get (emacsvox-terminal--profile-evidence) :input))))
          nil)
         (live (emacsvox-terminal--settle-terminal snapshot diff prompt))
         (t
          (emacsvox-terminal--retain-screen-change diff snapshot)
          (emacsvox-terminal--diagnose-output 'retained 'reviewing-scrollback)
          nil))))))

(provide 'emacsvox-terminal-decision)
;;; emacsvox-terminal-decision.el ends here
