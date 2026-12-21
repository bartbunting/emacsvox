;;; emacsvox-terminal-presentation.el --- Terminal status and output presentation  -*- lexical-binding: t; -*-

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
;; Terminal status and output presentation.

;;; Code:

(require 'emacsvox-terminal-render)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-terminal-program)
(require 'emacsvox-terminal-lifecycle)
(eval-when-compile (require 'cl-lib))

;; The entry point supplies user preferences.
(defvar emacsvox-eat-prompt-feedback)
(defvar emacsvox-eat-verbosity)
(defvar emacsvox-eat-running-output)
(defvar emacsvox-eat-monitor-background-output)
(defconst emacsvox-terminal--bell-minimum-interval 0.5
  "Minimum seconds between spoken bells from one terminal.")

(defconst emacsvox-terminal--metadata-minimum-interval 1.0
  "Minimum seconds between automatic terminal metadata announcements.")

(defconst emacsvox-terminal--background-cue-minimum-interval 5.0
  "Minimum seconds between cues for one monitored background terminal.")

(defvar-local emacsvox-terminal--last-status-spoken-at 0.0
  "Time at which automatic terminal status speech was most recently submitted.")

(defvar-local emacsvox-terminal--last-bell-spoken-at nil
  "Time at which Emacsvox most recently announced a terminal bell.")

(defvar-local emacsvox-terminal--last-metadata-spoken-at nil
  "Time at which terminal metadata was most recently announced automatically.")

(defvar-local emacsvox-terminal--unread-output-count 0
  "Number of quiesced background-output bursts not yet acknowledged.")

(defvar-local emacsvox-terminal--last-background-cue-at nil
  "Time at which monitored background output most recently played a cue.")

(defvar-local emacsvox-terminal--last-focus-presentation-identity nil
  "Identity of the most recently spoken terminal focus object.")

(defvar-local emacsvox-terminal--last-running-update nil
  "Output series and time of its last sampled line.")

(defun emacsvox-terminal--facts (role event &optional operation properties)
  "Return terminal command-interaction facts for ROLE and EVENT.
OPERATION and additional PROPERTIES are optional."
  (append
   (list :role role
         :command-interaction-kind 'shell
         :events (list event))
   (when operation (list :command-operation operation))
   properties))

(defun emacsvox-terminal--submit
    (content facts occasion &optional icon delivery-policy replacement-key)
  "Submit terminal CONTENT with semantic and delivery metadata.
FACTS, OCCASION, and compatibility ICON describe presentation.  Optional
DELIVERY-POLICY and REPLACEMENT-KEY control whole-transaction delivery."
  (apply
   #'emacsvox-aural-submit content
   (append
    (list :facts facts :module 'eat :occasion occasion)
    (when delivery-policy (list :delivery-policy delivery-policy))
    (when replacement-key (list :replacement-key replacement-key))
    (list
     :compatibility-actions
     (when icon
       (list (emacsvox-aural-compatibility-icon icon)))))))

(defun emacsvox-terminal--present-process-exit (subject status code)
  "Present SUBJECT's exit using confirmed STATUS and optional numeric CODE."
  (let* ((normal (or (eq status 'closed) (and (eq status 'exit) (eql code 0))))
         (text (cond
                (normal (concat subject " exited"))
                ((eq status 'signal)
                 (if (integerp code) (format "%s ended by signal %d" subject code)
                   (concat subject " ended by signal")))
                ((and (eq status 'exit) (integerp code))
                 (format "%s exited with status %d" subject code))
                (t (concat subject " ended")))))
    (emacsvox-terminal--submit
     text
     (emacsvox-terminal--facts
      'command-interaction 'command-process-exited 'process-exit
      (when (integerp code) (list :command-exit-status code)))
     'notification (if normal 'close-object 'warn-user))))

(defconst emacsvox-terminal--maximum-deletion-characters 32
  "Maximum characters spoken from one observed deletion burst.")

(defun emacsvox-terminal--deleted-character-name (character)
  "Return a nonempty spoken name for deleted CHARACTER."
  (let ((name (and character (tts-char-to-speech character))))
    (if (and name (not (string-empty-p (string-trim name))))
        (string-trim name)
      (char-to-string character))))

(defun emacsvox-terminal--deleted-text-content (text intent)
  "Return bounded spoken deletion TEXT described by INTENT."
  (let* ((length (length text))
         (limit (min length emacsvox-terminal--maximum-deletion-characters))
         (additional (- length limit))
         (count (or (plist-get intent :count) 1))
         (action (plist-get intent :action))
         (bounded
          (if (eq action 'backspace)
              (substring text (- length limit))
            (substring text 0 limit)))
         (content
          (cond
           ((and (> count 1) (memq action '(backspace delete)))
            (let ((characters (string-to-list bounded)))
              (when (eq action 'backspace)
                (setq characters (nreverse characters)))
              (mapconcat
               (lambda (char)
                 (if (emacsvox-is-alpha-p char)
                     (char-to-string char)
                   (emacsvox-terminal--deleted-character-name char)))
               characters " ")))
           (t
            (let ((sanitized
                   (emacsvox-terminal--sanitize-output-row bounded)))
              (if (string-empty-p (string-trim sanitized))
                  (mapconcat
                   #'emacsvox-terminal--deleted-character-name
                   (string-to-list sanitized) " ")
                sanitized))))))
    (when (> additional 0)
      (setq content
            (format "%s, %d additional characters deleted"
                    content additional)))
    content))

(defun emacsvox-terminal--speak-deleted-character (character)
  "Announce a verified deleted CHARACTER with ordinary Emacs edit feedback."
  (let ((emacsvox-aural-submission-module 'eat)
        (emacsvox-aural-submission-occasion 'edit))
    (emacsvox-speak-edit-operation 'deletion)
    (emacsvox-speak-this-char character)))

(defun emacsvox-terminal--present-scroll-line (row)
  "Present one exposed ROW with the configured empty-line cue."
  (let ((key (emacsvox-terminal--delivery-key 'focus)))
    (if-let* ((text (emacsvox-terminal--bounded-output (list (string-trim-right row)))))
        (emacsvox-terminal--submit
         text (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation)
         'navigation nil 'replaceable key)
      (emacsvox-aural-submit-actions
       :facts (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation
                                        '(:line-condition empty))
       :module 'eat :occasion 'navigation :lane 'main
       :delivery-policy 'replaceable :replacement-key key)))
  t)

(defun emacsvox-terminal--present-main-screen-navigation (diff snapshot)
  "Present observed terminal editing movement in DIFF and SNAPSHOT."
  (when-let* ((content
               (emacsvox-terminal--main-screen-navigation-text diff snapshot)))
    (emacsvox-terminal--diagnose-output 'presentation-selected 'input-movement)
    (emacsvox-terminal--submit
     content
     (emacsvox-terminal--facts
      'command-input 'focus-entered 'command-navigation
      '(:command-input-origin current))
     'navigation nil 'replaceable
     (emacsvox-terminal--delivery-key 'main-navigation))
    t))

(defun emacsvox-terminal--reset-feedback (boundary)
  "Release review data and its associated speech limits at BOUNDARY."
  (let ((expired (emacsvox-terminal--feedback-expiry boundary)))
    (emacsvox-terminal--forget-feedback expired)
    (when (memq 'focus expired)
      (emacsvox-terminal--clear-program)
      (setq emacsvox-terminal--last-focus-presentation-identity nil
            emacsvox-terminal--last-status-spoken-at 0.0))
    (when (memq 'metadata expired)
      (setq emacsvox-terminal--last-metadata-spoken-at nil
            emacsvox-terminal--last-running-update nil))
    (when (memq 'bell expired) (setq emacsvox-terminal--last-bell-spoken-at nil))))

(defun emacsvox-terminal--discard-stale-focus ()
  "Allow a new announcement when the old focus is no longer present."
  (when (emacsvox-terminal--retire-stale-focus)
    (setq emacsvox-terminal--last-focus-presentation-identity nil)))

(defun emacsvox-terminal--retain-screen-change (diff snapshot)
  "Retain DIFF at SNAPSHOT and release the previous focus if it changed."
  (emacsvox-terminal--remember-screen-change diff snapshot)
  (when (plist-get diff :prompt-status-changed)
    (let ((status (plist-get diff :new-prompt-status)))
      (emacsvox-terminal--record-shell status (emacsvox-terminal--prompt-status-text status))))
  (unless (equal (plist-get emacsvox-terminal--last-likely-focus :identity)
                 emacsvox-terminal--last-focus-presentation-identity)
    (setq emacsvox-terminal--last-focus-presentation-identity nil)))

(defun emacsvox-terminal--claim-focus (identity &optional repeat)
  "Accept IDENTITY for speech if it changed or REPEAT is requested."
  (when (or repeat (not (equal identity emacsvox-terminal--last-focus-presentation-identity)))
    (setq emacsvox-terminal--last-focus-presentation-identity identity)
    t))

(defun emacsvox-terminal--present-likely-focus (focus)
  "Present non-repeated FOCUS as replaceable terminal navigation."
  (let ((identity (plist-get focus :identity)))
    (when (and (emacsvox-terminal--automatic-focus-p focus)
               identity
               (emacsvox-terminal--claim-focus identity))
      (emacsvox-terminal--diagnose-output 'presentation-selected 'focus)
      (emacsvox-terminal--submit
       (format
        (if (eq (plist-get focus :kind) 'highlight)
            "Highlight: %s"
          "Terminal row: %s")
        (plist-get focus :text))
       (emacsvox-terminal--facts
        'command-output 'focus-entered 'output-navigation)
       'navigation nil 'replaceable
       (emacsvox-terminal--delivery-key 'focus))
      t)))

(defun emacsvox-terminal--present-reader-focus (type value entering)
  "Read VALUE of TYPE rows or selection, orienting on ENTERING."
  (let ((text
         (if (eq type 'rows)
             (mapconcat (lambda (row)
                          (emacsvox-terminal--speech-row (emacsvox-terminal--sanitize-output-row row)))
                        value "\n")
           (emacsvox-terminal--render-description value #'emacsvox-terminal--bounded-output))))
    (if entering
        (emacsvox-terminal--submit text (emacsvox-terminal--facts 'command-output 'command-output-received)
                      'continuous)
      (emacsvox-terminal--submit text (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation)
                    'navigation nil 'replaceable (emacsvox-terminal--delivery-key 'focus)))))

(defun emacsvox-terminal--present-reader-results (results entering)
  "Present confirmed RESULTS in order, using the first for orientation on ENTERING.
Output and prompts use the same delivery and preferences as shell replies."
  (dolist (result results)
    (pcase-let ((`(,type ,reason ,value) result))
      (cond
       ((eq type 'prompt) (emacsvox-terminal--present-ready-prompt value))
       ((eq type 'line)
        (emacsvox-terminal--diagnose-output 'presentation-selected reason)
        (emacsvox-terminal--present-scroll-line value))
       ((eq emacsvox-eat-verbosity 'terse))
       ((eq type 'output)
        (when-let* ((content (emacsvox-terminal--command-output value)))
          (emacsvox-terminal--diagnose-output 'presentation-selected reason)
          (emacsvox-terminal--present-command-output content nil)))
       ((memq type '(rows selection))
        (emacsvox-terminal--diagnose-output 'presentation-selected reason)
        (emacsvox-terminal--present-reader-focus type value entering)))
      (setq entering nil))))

(defun emacsvox-terminal--present-ready-prompt (text)
  "Present identified prompt TEXT according to the buffer's prompt preference."
  (let ((facts (emacsvox-terminal--facts 'command-prompt 'command-prompt-ready)))
    (pcase emacsvox-eat-prompt-feedback
      ('silent (emacsvox-terminal--diagnose-output 'retained 'prompt-silent))
      ('text (unless (string-empty-p text)
               (emacsvox-terminal--diagnose-output 'presentation-selected 'prompt-text)
               (emacsvox-terminal--submit text facts 'continuous)))
      ('earcon
       (emacsvox-terminal--diagnose-output 'presentation-selected 'prompt-cue)
       (emacsvox-aural-submit-actions
        :facts facts :module 'eat :occasion 'continuous :lane 'main
        :compatibility-actions (list (emacsvox-aural-compatibility-icon 'item)))))))

(defun emacsvox-terminal--final-status-p (text)
  "Return non-nil when status TEXT describes completion or failure."
  (let ((case-fold-search t))
    (or
     (and
      (string-match "\\([0-9]+\\(?:\\.[0-9]+\\)?\\)%" text)
      (>= (string-to-number (match-string 1 text)) 100))
     (string-match-p
      "\\_<\\(?:complete\\|completed\\|done\\|failed\\|error\\)\\_>"
      text))))

(defun emacsvox-terminal--present-status (text)
  "Retain and, when due, present terminal status TEXT."
  (let ((now (float-time)))
    (emacsvox-terminal--retain-status text)
    (when (and (not (emacsvox-terminal--reported-percentage-p text))
               (not (emacsvox-terminal--progress-bar-p text))
               (or (emacsvox-terminal--final-status-p text)
                   (>= (- now emacsvox-terminal--last-status-spoken-at)
                       emacsvox-terminal--status-minimum-interval)))
      (setq emacsvox-terminal--last-status-spoken-at now)
      (when-let* ((content (emacsvox-terminal--bounded-output (list text))))
        (emacsvox-terminal--submit
         content
         (emacsvox-terminal--facts 'command-output 'command-output-received)
         'continuous nil 'replaceable
         (emacsvox-terminal--delivery-key 'status))))))

(defun emacsvox-terminal--present-question (text diff snapshot)
  "Read TEXT confirmed by DIFF and SNAPSHOT with at most one cue.
An ordinary main-screen question stays with its preceding output.
Use the question cue when the field also explains a program alert."
  (let ((main (plist-get diff :shell-question))
        (alternate (plist-get snapshot :alternate-screen)))
    (if (and main (not (eq (plist-get emacsvox-terminal--program :source) 'report)))
        (emacsvox-terminal--present-command-output text nil)
      (emacsvox-terminal--submit
       text (emacsvox-terminal--facts 'command-output 'focus-entered 'output-navigation)
       'navigation (and (or main alternate) 'ask-question)
       'replaceable (emacsvox-terminal--delivery-key 'focus)))))

(defun emacsvox-terminal--present-program ()
  "Present one program report with its cue on the terminal's speech stream."
  (let* ((state (plist-get emacsvox-terminal--program :state))
         (final (memq state '(done error cancelled))))
    (when (or (memq state '(blocked error cancelled))
              (and (not (eq emacsvox-eat-verbosity 'terse))
                   (or (eq state 'done) (emacsvox-terminal--progress-due-p))))
      (when (eq state 'working)
        (setq emacsvox-terminal--last-status-spoken-at (float-time)))
      (emacsvox-terminal--program-presented)
      (emacsvox-terminal--diagnose-output
       'presentation-selected (pcase state
                                ('working 'program-progress)
                                ('blocked 'program-wait)
                                (_ 'program-result)))
      (emacsvox-terminal--submit
       (emacsvox-terminal--program-label)
       (pcase state
         ('working (emacsvox-terminal--facts 'command-output 'command-output-received))
         ('blocked (emacsvox-terminal--facts 'command-interaction 'state-changed))
         ('done (emacsvox-terminal--facts 'command-interaction 'operation-completed))
         ('cancelled (emacsvox-terminal--facts 'command-interaction 'state-changed))
         ('error (emacsvox-terminal--facts 'command-interaction 'operation-failed)))
       (if final 'state-change 'continuous)
       (pcase state ('blocked 'ask-short-question) ('done 'task-done) ('error 'warn-user))
       ;; Final results must survive the retirement of this terminal's
       ;; replaceable updates when the process exits straight away.
       (if final 'ordered 'replaceable)
       (unless final (emacsvox-terminal--delivery-key 'status))))))

(defun emacsvox-terminal--present-prompt-status (diff)
  "Present the conservative automatic shell prompt status represented by DIFF.
Failures are always announced.  A success is announced only at verbose
terminal verbosity after observed command activity."
  (when (plist-get diff :prompt-status-changed)
    (let ((old (plist-get diff :old-prompt-status))
          (new (plist-get diff :new-prompt-status)))
      (cond
       ;; One command can send a final report and its shell exit code
       ;; in the same read.  Keep one result, before the ready prompt.
       ((and (or emacsvox-terminal--program-timer emacsvox-terminal--program-announced)
             (emacsvox-terminal--program-result-p new))
        (when emacsvox-terminal--program-timer
          (emacsvox-terminal--cancel-program)
          (emacsvox-terminal--present-program)))
       ((eq new 'failure)
        (emacsvox-terminal--submit
         "Shell command failed"
         (emacsvox-terminal--facts 'command-interaction 'operation-failed)
         'notification 'warn-user))
       ((and (eq new 'success)
             (eq emacsvox-eat-verbosity 'verbose)
             (or (plist-get diff :command-completed)
                 (memq old '(running failure))))
        (emacsvox-terminal--submit
         "Shell command succeeded"
         (emacsvox-terminal--facts 'command-interaction 'operation-completed)
         'state-change 'task-done))))))

(defun emacsvox-terminal--metadata-lines (diff snapshot)
  "Return human descriptions of metadata changed in DIFF at SNAPSHOT."
  (let (lines)
    (when (plist-get diff :title-changed)
      (push
       (if-let* ((title (plist-get snapshot :title))
                 ((not (string-empty-p title))))
           (format "Terminal title: %s" title)
         "Terminal title cleared")
       lines))
    (when (plist-get diff :cwd-changed)
      (push
       (if-let* ((cwd (plist-get snapshot :cwd))
                 ((not (string-empty-p cwd))))
           (format "Working directory: %s" cwd)
         "Working directory unavailable")
       lines))
    (nreverse lines)))

(defun emacsvox-terminal--present-metadata-change (diff snapshot)
  "Present verbose terminal metadata changed in DIFF at SNAPSHOT when due."
  (when (eq emacsvox-eat-verbosity 'verbose)
    (when-let* ((lines (emacsvox-terminal--metadata-lines diff snapshot)))
      (let ((now (float-time)))
        (when (or (null emacsvox-terminal--last-metadata-spoken-at)
                  (>= (- now emacsvox-terminal--last-metadata-spoken-at)
                      emacsvox-terminal--metadata-minimum-interval))
          (setq emacsvox-terminal--last-metadata-spoken-at now)
          (emacsvox-terminal--submit
           (string-join lines "\n")
           (emacsvox-terminal--facts 'command-interaction 'state-changed)
           'state-change nil 'replaceable
           (emacsvox-terminal--delivery-key 'metadata)))))))

(defun emacsvox-terminal--alternate-screen-transitions (diff snapshot)
  "Return chronological alternate-screen states represented by DIFF.
SNAPSHOT supplies the final state when DIFF was not produced by the observer."
  (or (plist-get diff :alternate-screen-transitions)
      (and (plist-get diff :alternate-screen-changed)
           (list (not (null (plist-get snapshot :alternate-screen)))))))

(defun emacsvox-terminal--present-alternate-screen-transitions (states)
  "Present each alternate-screen state in chronological STATES once."
  (dolist (entered-p states)
    (emacsvox-terminal--submit
     (if entered-p
         "Terminal application screen entered"
       "Terminal application screen exited")
     (emacsvox-terminal--facts
      'command-interaction
      (if entered-p 'operation-started 'operation-completed))
     'state-change
     (if entered-p 'open-object 'close-object))))

(defun emacsvox-terminal--acknowledge-background-output ()
  "Release the unread count and the previous background cue."
  (setq emacsvox-terminal--unread-output-count 0
        emacsvox-terminal--last-background-cue-at nil))

(defun emacsvox-terminal--count-background-burst ()
  "Count one unread burst, retaining no terminal content."
  (setq emacsvox-terminal--unread-output-count (min most-positive-fixnum (1+ emacsvox-terminal--unread-output-count))))

(defun emacsvox-terminal--cue-background-output ()
  "Play a bounded content-free cue for monitored background output."
  (let ((now (float-time)))
    (when (and (not (active-minibuffer-window))
               (or (null emacsvox-terminal--last-background-cue-at)
                   (>= (- now emacsvox-terminal--last-background-cue-at)
                       emacsvox-terminal--background-cue-minimum-interval)))
      (setq emacsvox-terminal--last-background-cue-at now)
      (condition-case nil
          (emacsvox-icon 'more)
        (error nil)))))

(defun emacsvox-terminal--present-unread-output-count ()
  "Report and acknowledge this selected terminal's unread output count."
  (when (and emacsvox-eat-monitor-background-output
             (not emacsvox-terminal--secure-input-active-p)
             (emacsvox-terminal--selected-buffer-p)
             (> emacsvox-terminal--unread-output-count 0))
    (let ((count emacsvox-terminal--unread-output-count))
      (emacsvox-terminal--submit
       (if (= count 1)
           "One unread terminal output burst"
         (format "%d unread terminal output bursts" count))
       (emacsvox-terminal--facts 'command-interaction 'object-changed)
       'notification)
      (emacsvox-terminal--acknowledge-background-output))))

(defun emacsvox-terminal--present-command-output (content running)
  "Present ordinary CONTENT, throttling only sampled RUNNING updates."
  (setq content (emacsvox-terminal--without-reported-percentage content))
  (let ((facts (emacsvox-terminal--facts 'command-output 'command-output-received)))
    (cond
     ((string-empty-p content) nil)
     ((and running (eq emacsvox-eat-running-output 'latest))
      (let ((now (float-time)))
        (if (and (eql (car emacsvox-terminal--last-running-update) emacsvox-terminal--output-series)
                 (< (- now (cdr emacsvox-terminal--last-running-update)) emacsvox-terminal--status-minimum-interval))
            (emacsvox-terminal--diagnose-output 'retained 'running-output-throttled)
          (setq emacsvox-terminal--last-running-update (cons emacsvox-terminal--output-series now))
          (emacsvox-terminal--submit content facts 'continuous nil 'replaceable
                                 (emacsvox-terminal--delivery-key 'running-output)))))
     ((eq emacsvox-eat-running-output 'all)
      (dolist (group (emacsvox-terminal--ordered-groups content))
        (unless (string-blank-p group)
          (emacsvox-terminal--submit group facts 'continuous))))
     (t (emacsvox-terminal--submit content facts 'continuous)))))

(defun emacsvox-terminal--present-output-rows (rows)
  "Present completed terminal output ROWS according to the running choice."
  (when-let* ((content (emacsvox-terminal--command-output rows t)))
    (emacsvox-terminal--present-command-output content t)))

(defun emacsvox-terminal--present-bell (now)
  "Offer the terminal bell observed at NOW for optional spoken labels.
The terminal's callback already provides the configured bell."
  (when (and (not emacsvox-terminal--secure-input-active-p) (not emacsvox-terminal--interpretation-paused)
             (emacsvox-terminal--selected-buffer-p)
             (emacsvox-terminal--following-live-p)
             (or (null emacsvox-terminal--last-bell-spoken-at)
                 (>= (- now emacsvox-terminal--last-bell-spoken-at) emacsvox-terminal--bell-minimum-interval)))
    (setq emacsvox-terminal--last-bell-spoken-at now)
    (emacsvox-aural-submit-actions
     :facts (emacsvox-terminal--facts 'command-interaction 'command-terminal-bell)
     :module 'eat :occasion 'notification)))

(provide 'emacsvox-terminal-presentation)
;;; emacsvox-terminal-presentation.el ends here
