;;; emacsvox-org-tasks.el --- Task states, priorities and time in Org  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, org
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

;; Report the actual result of a task edit, including repeated and
;; blocked changes.  Read priorities from the source heading in both
;; documents and agendas.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-submission)
(require 'emacsvox-input-protection)
(require 'emacsvox-speak-characters)
(require 'emacsvox-org-presentation)
(require 'emacsvox-org-outline)
(require 'emacsvox-org-context)
(require 'org)

(defvar org-ans2 nil)
(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)

;;; Task states

(defun emacsvox-org--present-todo (changed already repeat)
  "Read a single task's state, including Org's ALREADY or REPEAT notice.
Only use the change cue when CHANGED is non-nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((state (or (org-get-todo-state) "State unset")))
      (cond
       ((not changed)
        (emacsvox-org--submit-text
         (or (and emacsvox-speak-messages already) state)
         (emacsvox-org-heading-facts) 'inspection))
       ((and repeat emacsvox-speak-messages)
        ;; Keep the heading voice on the keyword and the date's own faces
        ;; on the planning information, in one uninterrupted submission.
        (emacsvox-org--submit-message-feedback
         (emacsvox-org--feedback-facts 'org-content 'state-changed 'todo-changed)
         'state-change 'button
         (concat (propertize state emacsvox-aural-facts-property
                             (emacsvox-org-heading-facts 'state-changed 'todo-changed))
                 ", " repeat)))
       (t
        (emacsvox-org--submit-message-feedback
         (emacsvox-org-heading-facts 'state-changed 'todo-changed)
         'state-change 'button state))))))

(defun emacsvox--advice-org-todo-around (original &rest arguments)
  "Report the final task states once for the interactive TODO command."
  (if (not (ems-interactive-p 'org-todo))
      (apply original arguments)
    (let* ((group (and org-loop-over-headlines-in-active-region (org-region-active-p)))
           (source (current-buffer))
           (seen (make-hash-table :test #'eql))
           (unchanged 0) states already repeat
           ;; Org chooses the headings to process.  A repeating task can
           ;; reach DONE and return to TODO in two calls for the same heading.
           (org-trigger-hook
            (cons (lambda (change)
                    (when (and (eq (current-buffer) source)
                               (eq (plist-get change :type) 'todo-state-change))
                      (let ((pos (marker-position (plist-get change :position))))
                        (unless (gethash pos seen)
                          (puthash pos t seen)
                          (if (equal (plist-get change :from) (plist-get change :to))
                              (cl-incf unchanged)
                            (push (emacsvox-org--todo-label) states))))))
                  org-trigger-hook))
           (outer (bound-and-true-p emacsvox--message-presenter))
           (emacsvox--message-presenter
            (lambda (args result)
              (cond
               ((equal (car args) "TODO state was already %s")
                (setq already (apply #'format args)))
               ((equal (car args) "TODO state changed to %s") t)
               ((and (stringp (car args)) (eq (car args) org-log-post-message)
                     (string-prefix-p "Entry repeats: " (car args)))
                (setq repeat (string-trim-right (car args))))
               ;; Blocked headings in a selection never run the trigger hook.
               ((and group
                     (equal (car args) "TODO state change from %s to %s blocked (by %s)"))
                (cl-incf unchanged))
               (outer (funcall outer args result))))))
      ;; Org signals a blocked single task only for an interactive call.
      ;; Its own recursive calls over a region must remain noninteractive.
      (prog1 (apply #'funcall-interactively original arguments)
        (setq emacsvox-org--context-feedback-pending nil)
        (cond
         (emacsvox-org--agenda-todo-result
          (funcall emacsvox-org--agenda-todo-result states repeat))
         (group (emacsvox-org--present-todo-totals states unchanged))
         (t (emacsvox-org--present-todo states already repeat)))))))

;;; Task edits in documents and agendas

(defun emacsvox-org--present-source-task (result action)
  "Present RESULT and the task title once, with a change cue for ACTION."
  (save-excursion
    (org-back-to-heading t)
    (let ((title (emacsvox-org--agenda-source-title (point-marker))))
      (emacsvox-org--submit-text
       (concat result (when (and title (not (string-empty-p title))) (concat " " title)))
       (emacsvox-org-heading-facts (and action 'state-changed) action)
       (if action 'state-change 'inspection) (and action 'button)))))

(defun emacsvox-org--priority-score (original arguments)
  "Read the score Org shows when calling ORIGINAL with ARGUMENTS."
  (let* (score
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (args result)
            (if (equal (car args) "Priority is %d")
                (setq score (apply #'format args))
              (and outer (funcall outer args result))))))
    (prog1 (apply original arguments)
      (when score
        (emacsvox-org--submit-text
         score (if (derived-mode-p 'org-agenda-mode)
                   '(:role org-agenda-entry)
                 (or (emacsvox-org-heading-facts) '(:role org-content)))
         'inspection)))))

(defun emacsvox-org--task-priority ()
  "Return the task's explicit priority in its configured face."
  (let ((entry (if (derived-mode-p 'org-agenda-mode)
                   (org-get-at-bol 'org-hd-marker) (point-marker))))
    (when (and entry (marker-buffer entry))
      (org-with-point-at entry
        (unless (org-before-first-heading-p)
          (org-back-to-heading t)
          (when (looking-at org-priority-regexp)
            (let ((value (emacsvox-org--agenda-source-text (match-beginning 2) (match-end 2))))
              (propertize value 'face (org-get-priority-face (org-priority-to-value value))))))))))

(defun emacsvox-org--change-priority (original arguments)
  "Report the priority after calling ORIGINAL with ARGUMENTS."
  (let ((before (emacsvox-org--task-priority))
        (emacsvox-speak-messages nil))
    (prog1 (apply original arguments)
      (let* ((after (emacsvox-org--task-priority))
             (action (unless (equal before after) 'priority-changed))
             (result (cond (after (concat "Priority " after))
                           (before "Priority removed")
                           (t "No priority"))))
        (setq emacsvox-org--context-feedback-pending nil)
        (if (derived-mode-p 'org-agenda-mode)
            (emacsvox-org--present-agenda-task result action)
          (emacsvox-org--present-source-task result action))))))

(defun emacsvox-org--priority (target original arguments)
  "Distinguish a priority score from an edit by TARGET.
Call ORIGINAL once with ARGUMENTS in either case."
  (cond
   ((not (ems-interactive-p target)) (apply original arguments))
   ((or (memq target '(org-priority-show org-show-priority))
        (equal (car arguments) '(4)))
    (emacsvox-org--priority-score original arguments))
   (t (emacsvox-org--change-priority original arguments))))

;;; Dates and clock navigation

(defun emacsvox-org--timestamp-bounds (&optional prompt)
  "Return the bounds of the timestamp Org can edit at point.
Between range dates the date PROMPT can replace the second one."
  (save-match-data
    (save-excursion
      (when (or (org-at-timestamp-p 'lax)
                (and prompt (org-at-date-range-p t)
                     (progn (skip-chars-forward "-") (org-at-timestamp-p 'lax))))
        (cons (match-beginning 0) (match-end 0))))))

(defun emacsvox-org--date-protection (start end)
  "Return speech properties to carry through a date edit from START to END."
  (append
   (when-let* ((mask (emacsvox-aural--word-protection start end)))
     (list 'emacsvox-aural--password-source mask))
   (when (cl-loop for pos = start then (next-char-property-change pos end)
                  while (< pos end)
                  thereis (emacsvox-speak--muted-character-p pos))
     '(personality inaudible))))

(defun emacsvox-org--preserve-timestamp (original &rest arguments)
  "Keep speech protection when ORIGINAL replaces a date using ARGUMENTS.
Org deletes the entire timestamp, including its speech marks.  It also
copies the new date into the message for a repeating task."
  (let* ((bounds (and (derived-mode-p 'org-mode) (emacsvox-org--timestamp-bounds t)))
         (protection (and bounds (emacsvox-org--date-protection (car bounds) (cdr bounds))))
         (previous org-last-changed-timestamp))
    (prog1 (apply original arguments)
      ;; Repeating the insert command can append the other end of a range.
      (when-let* (protection (now (emacsvox-org--timestamp-bounds))
                  ((= (car bounds) (car now))))
        (when-let* ((mask (plist-get protection 'emacsvox-aural--password-source)))
          (emacsvox--protect-yanked-range (car now) (cdr now) mask t))
        (when (and (not (eq previous org-last-changed-timestamp))
                   (equal org-last-changed-timestamp
                          (buffer-substring-no-properties (car now) (cdr now))))
          (setq org-last-changed-timestamp
                (apply #'propertize org-last-changed-timestamp protection)))))))

(defun emacsvox-org--adjust-timestamp (target original arguments)
  "Read the date edited by TARGET after ORIGINAL runs with ARGUMENTS."
  ;; Agenda and inactive timestamps also use this command to replace a date.
  (when (eq target 'org-timestamp)
    (setq original (apply-partially #'emacsvox-org--preserve-timestamp original)))
  (cond
   ((not (ems-interactive-p target)) (apply original arguments))
   ((and (memq target '(org-timestamp-up-day org-timestamp-down-day))
         (org-at-heading-p) (not (emacsvox-org--timestamp-bounds)))
    ;; Away from a date, the day commands switch a heading's TODO state.
    (let ((ems--interactive-fn-name 'org-todo)) (apply original arguments)))
   (t
    (let* ((bounds (emacsvox-org--timestamp-bounds
                    (memq target '(org-timestamp org-time-stamp
                                   org-timestamp-inactive org-time-stamp-inactive))))
           (before (and bounds (buffer-substring-no-properties (car bounds) (cdr bounds))))
           (protection (and bounds (emacsvox-org--date-protection (car bounds) (cdr bounds))))
           (outer emacsvox--message-presenter)
           (emacsvox--message-presenter
            (lambda (args result)
              (or (member (car args) '("Timestamp is now %sactive" "Timestamp updated"))
                  (and outer (funcall outer args result))))))
      (prog1 (apply original arguments)
        (when-let* ((now (emacsvox-org--timestamp-bounds)))
          ;; Toggling brackets leaves Org's last changed timestamp untouched.
          (let* ((date (emacsvox-org--agenda-source-text (car now) (cdr now)))
                 (same (and bounds (= (car bounds) (car now))))
                 (changed (not (and same (equal date before))))
                 (text (cond
                        ((and same (/= (aref date 0) (aref before 0))
                              (equal (substring date 1 -1) (substring before 1 -1)))
                         (if (= (aref date 0) ?<) "Timestamp is now active"
                           "Timestamp is now inactive"))
                        (same (apply #'propertize date protection))
                        (t date))))
            (setq emacsvox-org--context-feedback-pending nil)
            (emacsvox-org--submit-text
             text (emacsvox-org--feedback-facts
                   'org-content (and changed 'object-changed) (and changed 'timestamp-changed))
             (if changed 'edit 'inspection) (and changed 'select-object)))))))))

(defun emacsvox--advice-org-eval-in-calendar-after (&rest _)
  "Submit the result of evaluating an Org calendar expression."
  (emacsvox-org--submit-text
   (format "%s" org-ans2)
   (emacsvox-org--feedback-facts
    'org-content 'focus-entered 'calendar-evaluated)
   'inspection))

(defun emacsvox--advice-org-clock-goto-around
    (original &rest arguments)
  "Navigate to the active Org clock with one native presentation."
  (if (not (eq ems--interactive-fn-name 'org-clock-goto))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--submit-text
         (if (eobp)
             (emacsvox-org--buffer-summary)
           (emacsvox-org--line-content))
         (emacsvox-org--feedback-facts
          'org-clock 'focus-entered 'clock-navigation)
         'navigation 'large-movement)))))

(provide 'emacsvox-org-tasks)

;;; emacsvox-org-tasks.el ends here
