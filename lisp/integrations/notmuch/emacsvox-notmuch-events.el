;;; emacsvox-notmuch-events.el --- Notmuch asynchronous search feedback -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop notmuch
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

;; Notmuch asynchronous search feedback.
;; Load through `emacsvox-notmuch'.  The facade owns activation.

;;; Code:

(require 'cl-lib)

;; Cross-module declarations.
(declare-function emacsvox-notmuch--leading-compatibility-actions "emacsvox-notmuch" (icon))
(declare-function emacsvox-notmuch--status-compatibility-actions "emacsvox-notmuch" (result status-icons occasion &optional include-attachments))
(declare-function emacsvox-notmuch--submit-content "emacsvox-notmuch" (text facts occasion compatibility-actions &optional delivery-policy interruption-policy))
(declare-function emacsvox-notmuch--submit-text-feedback "emacsvox-notmuch" (facts occasion icon text &optional delivery-policy interruption-policy))
(declare-function emacsvox-notmuch-format-search-result "emacsvox-notmuch-search" (result))
(declare-function emacsvox-notmuch-message-facts "emacsvox-notmuch" (message &optional event))
(defvar emacsvox-notmuch--tag-undo-buffer)
(defvar emacsvox-notmuch--pending-search-marks)
(defvar emacsvox--message-presenter)
(defvar ems--message-filter)
(defvar emacsvox-speak-messages)
(defvar emacsvox-notmuch-search-completion-style)
(defvar emacsvox-notmuch-search-status-icons)
(declare-function emacsvox-notmuch-speak-search-result "emacsvox-notmuch-search" (&optional result))
(declare-function emacsvox-notmuch-view-facts "emacsvox-notmuch" (kind action event))
(declare-function notmuch-search-process-sentinel "notmuch" (process event))
(declare-function notmuch-search-get-result "notmuch" (&optional pos))
;; End cross-module declarations.
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-frame-speech)

(defconst emacsvox-notmuch--search-process-property
  'emacsvox-notmuch-search-completion
  "Process property holding user-owned search completion state.")

(defconst emacsvox-notmuch--search-sentinel-finished-property
  'emacsvox-notmuch-search-sentinel-finished
  "Process property recording that Notmuch finished its search sentinel.")

(defvar-local emacsvox-notmuch--tracked-search-process nil
  "User-owned Notmuch process currently tracked in this search buffer.")

(defvar emacsvox-notmuch--search-foreground-window nil
  "Selected window before a search callback switched frames for speech.")

(defun emacsvox-notmuch--search-result-count (&optional buffer)
  "Count structured Notmuch search results in BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (let ((position (point-min))
          (limit (point-max))
          (count 0))
      (while (< position limit)
        (when (get-text-property position 'notmuch-search-result)
          (cl-incf count))
        (setq position
              (or
               (next-single-property-change
                position 'notmuch-search-result nil limit)
               limit)))
      count)))

(defun emacsvox-notmuch--refresh-all-p ()
  "Return non-nil during a silent refresh of every Notmuch view."
  (or (eq ems--interactive-fn-name 'notmuch-refresh-all-buffers)
      (eq this-command 'notmuch-refresh-all-buffers)))

(defun emacsvox-notmuch--poll-progress (text)
  "Announce the start of a mail check without interrupting speech.
Respect the visibility and filtering of Notmuch's original message TEXT."
  (when (and emacsvox-speak-messages (not inhibit-message)
             (stringp text)
             (not (and ems--message-filter (string-match-p ems--message-filter text))))
    (condition-case err
        (emacsvox-notmuch--submit-text-feedback
         (emacsvox-notmuch-view-facts 'search 'refresh nil)
         'notification nil "Polling mail" 'ordered 'none)
      (error
       ;; Speech availability must not prevent mail retrieval.
       (let ((emacsvox-speak-messages nil))
         (emacsvox-aural-diagnostic-log-event
          'message-feedback-error :condition (car err)))))))

(defun emacsvox--advice-notmuch-poll-around (original &rest arguments)
  "During Search G, announce polling once and let refresh give the result.
Keep the interactive command marker for the subsequent search."
  (if (not (and (eq ems--interactive-fn-name 'notmuch-poll-and-refresh-this-buffer)
                (derived-mode-p 'notmuch-search-mode)))
      (apply original arguments)
    (let* ((source (current-buffer))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args value)
              (cond
               ((and (eq source (current-buffer)) (equal args '("Polling mail...")))
                (emacsvox-notmuch--poll-progress value)
                t)
               ((and (eq source (current-buffer)) (equal args '("Polling mail...done"))) t)
               (outer (funcall outer args value))))))
      (apply original arguments))))

(defun emacsvox-notmuch--search-request-kind ()
  "Return the completion kind for the current user-owned search request.
Return nil for programmatic searches and the deliberately silent global
refresh command."
  (let ((owner ems--interactive-fn-name))
    (cond
     ((or (null owner) (emacsvox-notmuch--refresh-all-p)) nil)
     ((memq
       owner
       '(notmuch-search-refresh-view
         notmuch-refresh-this-buffer
         notmuch-poll-and-refresh-this-buffer))
      'refresh)
     (t 'search))))

(defun emacsvox-notmuch--search-buffer-focused-p (buffer)
  "Return non-nil when BUFFER is displayed in the selected window."
  (and
   (buffer-live-p buffer)
   (or (null emacsvox-notmuch--search-foreground-window)
       (eq emacsvox-notmuch--search-foreground-window (selected-window)))
   (eq buffer (window-buffer (selected-window)))))

(defun emacsvox-notmuch--call-for-search (state function &rest args)
  "Present search feedback on the frame and speech connection saved in STATE."
  (let* ((destination (plist-get state :destination))
         (frame (car destination))
         (endpoint (cdr destination)))
    (when (and (frame-live-p frame)
               (eq endpoint (emacsvox-frame-speech-endpoint frame)))
      (let ((emacsvox-notmuch--search-foreground-window
             (or emacsvox-notmuch--search-foreground-window (selected-window))))
        (with-selected-frame frame
          (apply #'emacsvox-frame-speech-call endpoint function args))))))

(defun emacsvox-notmuch--search-summary (kind count)
  "Return a generic completed-search summary for KIND with COUNT results."
  (format
   "%s, %d %s"
   (if (eq kind 'refresh) "Search refreshed" "Search complete")
   count
   (if (= count 1) "thread" "threads")))

(defun emacsvox-notmuch--search-completion-facts (kind event)
  "Return completion facts for search KIND and EVENT."
  (emacsvox-notmuch-view-facts
   'search (if (eq kind 'refresh) 'refresh 'search) event))

(defun emacsvox-notmuch--notify-search-feedback (facts icon &optional text)
  "Send generic Notmuch search feedback through the notification stream.
FACTS describe the event, ICON is its leading cue, and TEXT is optional."
  (emacsvox-aural-submit-notification
   text
   :facts facts
   :module 'notmuch
   :occasion 'notification
   :compatibility-actions
   (emacsvox-notmuch--leading-compatibility-actions icon)))

(defun emacsvox-notmuch--announce-search-start ()
  "Signal that a user-owned non-refresh Notmuch search has started."
  (emacsvox-notmuch--submit-text-feedback
   (emacsvox-notmuch-view-facts 'search 'search nil)
   'state-change 'progress nil))

(defun emacsvox-notmuch--search-completion-feedback
    (buffer kind facts icon &optional text)
  "Present search KIND's completion in BUFFER using FACTS, ICON and TEXT.
A user-owned refresh joins primary speech without interrupting current speech,
even after leaving BUFFER.  Navigation can cancel it.  Other completions use
notifications."
  (with-current-buffer buffer
    (if (eq kind 'refresh)
        (emacsvox-notmuch--submit-text-feedback
         facts 'notification icon text 'ordered 'none)
      (emacsvox-notmuch--notify-search-feedback facts icon text))))

(defun emacsvox-notmuch--maybe-speak-initial-search-result (process)
  "Speak PROCESS's selected result once, as soon as a complete row exists."
  (when-let* ((state (process-get
                     process emacsvox-notmuch--search-process-property))
              ((eq (plist-get state :kind) 'search))
              ((not (plist-get state :initial-result-spoken)))
              ((not (plist-get state :interacted)))
              (buffer (process-buffer process))
              ((emacsvox-notmuch--search-buffer-focused-p buffer)))
    (with-current-buffer buffer
      (when (and (eq major-mode 'notmuch-search-mode)
                 (eq emacsvox-notmuch--tracked-search-process process)
                 (eq emacsvox-notmuch-search-completion-style 'adaptive)
                 (not (input-pending-p)))
        (when-let* ((result (notmuch-search-get-result)))
          ;; Mark delivery before speech, which can itself process new output.
          (process-put
           process emacsvox-notmuch--search-process-property
           (plist-put (copy-sequence state) :initial-result-spoken t))
          (emacsvox-notmuch-speak-search-result result))))))

(defun emacsvox--advice-notmuch-search-process-filter-after (process _output)
  "Present the initial row after Notmuch has parsed new PROCESS output."
  (when-let* ((state (process-get process emacsvox-notmuch--search-process-property)))
    (emacsvox-notmuch--call-for-search
     state #'emacsvox-notmuch--maybe-speak-initial-search-result process)))

(defun emacsvox-notmuch--announce-foreground-search-complete
    (buffer count)
  "Present completed focused search BUFFER with final result COUNT."
  (with-current-buffer buffer
    (let* ((summary (emacsvox-notmuch--search-summary 'search count))
           (result (notmuch-search-get-result))
           (view-facts
            (emacsvox-notmuch--search-completion-facts
             'search 'mail-view-opened)))
      (if result
          (let* ((summary-content (concat summary "\n"))
                 (result-content
                  (emacsvox-notmuch-format-search-result result))
                 (result-facts
                  (emacsvox-notmuch-message-facts result 'focus-entered)))
            (add-text-properties
             0 (length summary-content)
             (list
              emacsvox-aural-object-property 'search-summary
              emacsvox-aural-facts-property view-facts)
             summary-content)
            ;; Each field and separator needs the same message facts as
            ;; ordinary result navigation.  Keep them local to the row so
            ;; unread state and focus events cannot leak into the count.
            (let ((position 0)
                  (limit (length result-content)))
              (while (< position limit)
                (let ((end (next-single-property-change
                            position emacsvox-aural-facts-property
                            result-content limit)))
                  (put-text-property
                   position end emacsvox-aural-facts-property
                   (emacsvox-aural-merge-facts
                    result-facts
                    (get-text-property
                     position emacsvox-aural-facts-property result-content))
                   result-content)
                  (setq position end))))
            (add-text-properties
             0 (length result-content)
             (list emacsvox-aural-object-property 'search-result
                   emacsvox-aural-occasion-property 'navigation)
             result-content)
            (emacsvox-notmuch--submit-content
             (concat summary-content result-content)
             '(:role message) 'state-change
             (append
              (emacsvox-notmuch--leading-compatibility-actions 'task-done)
              (emacsvox-notmuch--status-compatibility-actions
               result emacsvox-notmuch-search-status-icons 'navigation))))
        (emacsvox-notmuch--submit-text-feedback
         view-facts 'state-change 'task-done summary)))))

(defun emacsvox-notmuch--announce-search-complete (state buffer)
  "Announce a successful completed search described by STATE in BUFFER."
  (let* ((kind (plist-get state :kind))
         (count (emacsvox-notmuch--search-result-count buffer))
         (summary (emacsvox-notmuch--search-summary kind count))
         (focused (emacsvox-notmuch--search-buffer-focused-p buffer))
         (interacted (plist-get state :interacted))
         (facts
          (emacsvox-notmuch--search-completion-facts
           kind 'refresh-completed)))
    (pcase emacsvox-notmuch-search-completion-style
      ('silent nil)
      ('cue
       (emacsvox-notmuch--search-completion-feedback
        buffer kind facts 'task-done))
      ('summary
       (emacsvox-notmuch--search-completion-feedback
        buffer kind facts 'task-done summary))
      ('adaptive
       (if (and
            (eq kind 'search)
            focused
            (not interacted)
            (not (plist-get state :initial-result-spoken))
            (not (input-pending-p)))
           (emacsvox-notmuch--announce-foreground-search-complete
            buffer count)
         (emacsvox-notmuch--search-completion-feedback
          buffer kind facts 'task-done summary)))
      (_
       (emacsvox-notmuch--search-completion-feedback
        buffer kind facts 'task-done summary)))))

(defun emacsvox-notmuch--note-search-interaction ()
  "Record a command issued while this Notmuch search is still running."
  (if-let* ((process emacsvox-notmuch--tracked-search-process)
            (state
             (process-get process emacsvox-notmuch--search-process-property)))
      (process-put
       process emacsvox-notmuch--search-process-property
       (plist-put (copy-sequence state) :interacted t))
    (setq emacsvox-notmuch--tracked-search-process nil)
    (remove-hook
     'pre-command-hook #'emacsvox-notmuch--note-search-interaction t)))

(defun emacsvox-notmuch--clear-tracked-search (process buffer)
  "Stop tracking completed search PROCESS in BUFFER when it still owns it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq emacsvox-notmuch--tracked-search-process process)
        (setq emacsvox-notmuch--tracked-search-process nil)
        (remove-hook
         'pre-command-hook #'emacsvox-notmuch--note-search-interaction t)))))

(defun emacsvox-notmuch--finish-search-process (process)
  "Deliver one terminal presentation for tracked Notmuch search PROCESS."
  (when-let* ((state
               (process-get process emacsvox-notmuch--search-process-property)))
    (process-put process emacsvox-notmuch--search-process-property nil)
    (let ((buffer (process-buffer process))
          (status (process-status process)))
      (emacsvox-notmuch--clear-tracked-search process buffer)
      (cond
       ((not (buffer-live-p buffer)) nil)
       ((and
         (eq status 'exit)
         (zerop (process-exit-status process)))
        (unless (plist-get state :tag-undo)
          (emacsvox-notmuch--call-for-search
           state #'emacsvox-notmuch--announce-search-complete state buffer)))
       (t
        (emacsvox-notmuch--call-for-search
         state #'emacsvox-notmuch--search-completion-feedback
         buffer (plist-get state :kind)
         (emacsvox-notmuch--search-completion-facts
          (plist-get state :kind) 'refresh-failed)
         'warn-user
         (if (eq (plist-get state :kind) 'refresh)
             "Search refresh failed"
           "Search failed")))))))

(defun emacsvox-notmuch--track-search-process (kind &optional destination)
  "Track the current buffer's Notmuch process as KIND for DESTINATION."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (let ((state (list :kind kind :interacted nil :destination
                       (or destination
                           (cons (selected-frame) (emacsvox-frame-speech-endpoint)))))
          (buffer (current-buffer)))
      (when (and (eq kind 'refresh) (eq buffer emacsvox-notmuch--tag-undo-buffer))
        (setq state (plist-put state :tag-undo t)))
      (process-put process emacsvox-notmuch--search-process-property state)
      (setq-local emacsvox-notmuch--tracked-search-process process)
      (add-hook
       'pre-command-hook #'emacsvox-notmuch--note-search-interaction nil t)
      ;; A small search can run its sentinel before `notmuch-search' returns.
      (if
          (process-get
           process emacsvox-notmuch--search-sentinel-finished-property)
          (emacsvox-notmuch--finish-search-process process)
        (emacsvox-notmuch--call-for-search
         state
         (lambda ()
           (when (and (eq kind 'search)
                      (emacsvox-notmuch--search-buffer-focused-p buffer))
             (emacsvox-notmuch--announce-search-start))
           ;; Output may already have arrived before tracking began.
           (emacsvox-notmuch--maybe-speak-initial-search-result process)))))))

(defvar emacsvox-notmuch--starting-search nil
  "Non-nil until a search with its own speech policy has a process.")

(defun emacsvox--advice-notmuch-search-around (original &rest arguments)
  "Track completion of a user-owned call to `notmuch-search'."
  (let* ((kind (emacsvox-notmuch--search-request-kind))
         (global (emacsvox-notmuch--refresh-all-p))
         (emacsvox-notmuch--starting-search (or kind global))
         (destination (and kind (cons (selected-frame) (emacsvox-frame-speech-endpoint)))))
    (prog1 (apply original arguments)
      (cond
       (kind (emacsvox-notmuch--track-search-process kind destination))
       (global
        (when-let* ((process (get-buffer-process (current-buffer))))
          (process-put process 'emacsvox-notmuch--global-refresh t)))))))

(defun emacsvox--advice-notmuch-start-notmuch-sentinel-around (original process event)
  "Run ORIGINAL for PROCESS and EVENT without repeating a failed search.
After the search sentinel, Notmuch logs the error and echoes the full
query.  Keep that diagnostic available for review.  A version mismatch
closes the search buffer and has its own explanation."
  (if (and (eq (process-get process 'sub-sentinel) #'notmuch-search-process-sentinel)
           (or (eq (process-status process) 'signal)
               (and (eq (process-status process) 'exit)
                    (not (memq (process-exit-status process) '(0 20 21)))))
           (or (process-get process emacsvox-notmuch--search-process-property)
               (process-get process 'emacsvox-notmuch--global-refresh)
               (and emacsvox-notmuch--starting-search
                    (eq (process-buffer process) (current-buffer)))))
      (let ((emacsvox-speak-messages nil))
        (funcall original process event))
    (funcall original process event)))

(defun emacsvox--advice-notmuch-search-process-sentinel-after (process _event)
  "Record and announce completion after Notmuch's sentinel for PROCESS."
  (process-put
   process emacsvox-notmuch--search-sentinel-finished-property t)
  (when (memq (process-status process) '(exit signal))
    (when-let* ((buffer (process-buffer process))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (when (and emacsvox-notmuch--pending-search-marks
                   (memq (get-buffer-process buffer) (list nil process)))
          (setq emacsvox-notmuch--pending-search-marks nil))))
    (emacsvox-notmuch--finish-search-process process)))

(provide 'emacsvox-notmuch-events)
;;; emacsvox-notmuch-events.el ends here
