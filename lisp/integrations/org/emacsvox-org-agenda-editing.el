;;; emacsvox-org-agenda-editing.el --- Org agenda edits and bulk actions  -*- lexical-binding: t; -*-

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

;; Follow the entries Org actually processes.  Report a single task or
;; the totals for a selection, including progress when a command stops
;; partway through.  The Org entry point installs the advice.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-org-agenda-reading)
(require 'emacsvox-org-presentation)
(require 'org)

(defvar emacsvox-speak-messages)
(defvar emacsvox--message-presenter)
(defvar org-agenda-loop-over-headlines-in-active-region)

(defvar emacsvox-org--agenda-region-buffer nil
  "Agenda in which Org is stepping through a selection.")

(defun emacsvox--advice-org-agenda-do-in-region-around (original &rest arguments)
  "Limit the final row workaround to Org's own selection loop."
  (let ((emacsvox-org--agenda-region-buffer (current-buffer)))
    (apply original arguments)))

(defun emacsvox-org--guard-agenda-step (original count)
  "End a selection if Org cannot advance to another item.
Org through 9.8.13 can process the last task forever when the
selection includes its newline.  The loop saves and restores point."
  (if (not (and (eq (current-buffer) emacsvox-org--agenda-region-buffer)
                (eql count 1)
                (not (eq ems--interactive-fn-name 'org-agenda-next-item))))
      (funcall original count)
    (let ((start (line-beginning-position)))
      (prog1 (funcall original count)
        (when (and (eq (current-buffer) emacsvox-org--agenda-region-buffer)
                   (= start (line-beginning-position)) (not (eobp)))
          (goto-char (point-max))
          (emacsvox-aural-diagnostic-log-event
           'org-agenda-region-stopped :reason 'no-progress :org-version org-version))))))

(defvar org-agenda-bulk-marked-entries)
(defvar emacsvox-org--marking-agenda nil
  "Non-nil while one command owns feedback for all its marks.")

(defun emacsvox-org--agenda-after-mark ()
  "Read the row where marking left point after the change is spoken."
  (let ((emacsvox-aural-submission-delivery-policy 'ordered)
        (emacsvox-aural-submission-interruption-policy 'none))
    (if (eobp)
        (emacsvox-org--submit-text emacsvox-org--agenda-end '(:role org-content) 'navigation)
      (emacsvox-org--agenda-row t))))

(defun emacsvox-org--change-agenda-marks (command original arguments)
  "Report marks changed by COMMAND when calling ORIGINAL with ARGUMENTS."
  (if (or emacsvox-org--marking-agenda (not (ems-interactive-p command)))
      (apply original arguments)
    (let* ((emacsvox-org--marking-agenda t)
           (emacsvox-speak-messages nil)
           (start (line-beginning-position))
           (single (pcase command
                     ('org-agenda-bulk-mark
                      (and (= (or (car arguments) 1) 1) (not (use-region-p))))
                     ('org-agenda-bulk-unmark (not (car arguments)))
                     ('org-agenda-bulk-toggle
                      (or (emacsvox-org--agenda-mark start) (not (use-region-p))))))
           (title (and single (emacsvox-org--agenda-task-title)))
           (before (length org-agenda-bulk-marked-entries))
           (invert (eq command 'org-agenda-bulk-toggle-all))
           (old (and invert (copy-sequence org-agenda-bulk-marked-entries))))
      (prog1
          (condition-case err
              (apply original arguments)
            (user-error
             (let ((added (- (length org-agenda-bulk-marked-entries) before)))
               (if (and (> added 0) (equal (cadr err) "Nothing to mark at point"))
                   (user-error "%d marked. %s" added (cadr err))
                 (signal (car err) (cdr err))))))
        (let* ((total (length org-agenda-bulk-marked-entries))
               (icon (cond ((and invert old (> total 0)
                                 (not (equal old org-agenda-bulk-marked-entries))) 'button)
                           ((> total before) 'mark-object)
                           ((< total before) 'deselect-object)))
               (marked (and single (emacsvox-org--agenda-mark start)))
               (result (cond
                        ((and single icon)
                         (string-trim-right (concat (if marked "Marked " "Unmarked ") title)))
                        (icon (format "%d marked" total))
                        (marked "Already marked")
                        ((memq command '(org-agenda-bulk-unmark org-agenda-bulk-unmark-all))
                         (if single "No entry to unmark here" "No entry to unmark"))
                        (t "No new marks")))
               (emacsvox-aural-submission-interruption-policy 'lane))
          (emacsvox-org--submit-text
           (if single
               (propertize result emacsvox-aural-object-property (list 'org-agenda-entry start))
             result)
           (append (emacsvox-org--feedback-facts
                    (if single 'org-agenda-entry 'org-content)
                    (and icon 'state-changed) (and icon 'agenda-mark-changed))
                   (when marked '(:states (marked))))
           (if icon 'state-change 'inspection) icon)
          (unless (= start (line-beginning-position))
            (emacsvox-org--agenda-after-mark)))))))

(defun emacsvox-org--agenda-todo (original arguments region)
  "Call ORIGINAL with ARGUMENTS, collecting each task processed in REGION."
  (let* ((messages emacsvox-speak-messages)
         (emacsvox-speak-messages nil)
         (unchanged 0) states state repeat
         (emacsvox-org--agenda-todo-result
          (lambda (changed date)
            (if changed (push (emacsvox-org--todo-label) states) (cl-incf unchanged))
            (unless region
              (setq state (if-let* ((keyword (org-get-todo-state)))
                              (propertize (emacsvox-org--todo-label) 'face (org-get-todo-face keyword))
                            "State unset")
                    repeat date)))))
    ;; Org checks interactivity before looping over a selection.  Its
    ;; recursive calls must retain their noninteractive arguments.
    (prog1 (apply #'funcall-interactively original arguments)
      (if region
          (emacsvox-org--present-todo-totals states unchanged)
        (when state
          (emacsvox-org--present-agenda-task
           state (and states 'todo-changed) (and messages repeat)))))))

(defvar emacsvox-org--agenda-edit-entry nil
  "Command and function observing the entries Org processes in a selection.")

(defun emacsvox-org--agenda-resignal (err progress)
  "Keep ERR and include PROGRESS when a selection was partly changed."
  (let ((data (cdr err)))
    (signal (car err)
            (cond ((not progress) data)
                  ((and (null data) (memq 'quit (get (car err) 'error-conditions)))
                   (list progress))
                  ((and (memq (car err) '(error user-error)) (stringp (car data)))
                   (cons (concat (car data) ", " progress) (cdr data)))
                  (t data)))))

(defun emacsvox-org--agenda-edit
    (command original arguments read-value action summarize report)
  "Observe COMMAND as it applies ORIGINAL to ARGUMENTS.
READ-VALUE gets the source marker before and after each edit.  For a
selection, SUMMARIZE takes the change count for ACTION.  For one entry,
REPORT receives the change count and the old and new values."
  (let ((emacsvox-speak-messages nil)
        (group (and org-agenda-loop-over-headlines-in-active-region (org-region-active-p)))
        (changed 0) (unchanged 0) before after)
    (cl-labels
        ((edit (fn args)
           (let ((marker (or (org-get-at-bol 'org-hd-marker) (org-get-at-bol 'org-marker)))
                 (emacsvox-org--agenda-edit-entry nil))
             (setq before (funcall read-value marker))
             (prog1 (apply fn args)
               (setq after (funcall read-value marker))
               (if (equal before after) (cl-incf unchanged) (cl-incf changed))))))
      (if group
          (let ((emacsvox-org--agenda-edit-entry (cons command #'edit)))
            (prog1
                (condition-case err
                    (apply #'funcall-interactively original arguments)
                  ((quit error)
                   (emacsvox-org--agenda-resignal
                    err (and (> changed 0) (funcall summarize changed)))))
              (emacsvox-org--agenda-edit-total
               (funcall summarize changed) changed unchanged action)))
        (prog1 (edit original arguments)
          (funcall report changed before after))))))

(defun emacsvox-org--agenda-edit-total (text changed unchanged action)
  "Report TEXT for CHANGED entries and count the UNCHANGED entries separately."
  (emacsvox-org--submit-text
   (concat text (when (> unchanged 0) (format ", %d unchanged" unchanged)))
   (emacsvox-org--feedback-facts
    'org-content (and (> changed 0) 'state-changed) (and (> changed 0) action))
   (if (> changed 0) 'state-change 'inspection)
   (and (> changed 0) (if (eq action 'agenda-entry-deleted) 'delete-object 'button))))

(defun emacsvox-org--agenda-delete (command original arguments)
  "Count entries deleted by COMMAND, keeping Org's confirmation for each one."
  (let ((prior (current-message)))
    (emacsvox-org--agenda-edit
     command original arguments
     (lambda (marker)
       (when (and marker (marker-buffer marker))
         (buffer-chars-modified-tick (marker-buffer marker))))
     'agenda-entry-deleted
     (lambda (changed) (format "%d deleted" changed))
     (lambda (_changed _before _after)
       (emacsvox-org--present-agenda-result
        'agenda-entry-deleted 'delete-object prior t "Agenda entry deleted")))))

(defun emacsvox-org--agenda-source-tags (marker)
  "Read local tags at MARKER with their source voices and masks."
  (when (and marker (marker-buffer marker))
    (org-with-point-at marker
      (beginning-of-line)
      (let ((case-fold-search nil))
        (when (and (looking-at org-complex-heading-regexp) (match-beginning 5))
          (split-string (emacsvox-org--agenda-source-text (match-beginning 5) (match-end 5))
                        ":" t))))))

(defun emacsvox-org--agenda-tag-result (before after)
  "Describe which tags changed from BEFORE to AFTER."
  (let ((added (seq-difference after before #'equal))
        (removed (seq-difference before after #'equal)))
    (cond ((and added removed)
           (concat "Added " (string-join added ", ") ", removed " (string-join removed ", ")))
          (added (concat "Added " (string-join added ", ")))
          (removed (concat "Removed " (string-join removed ", ")))
          ((equal before after) "Tags unchanged")
          (t (concat "Tags " (string-join after ", "))))))

(defvar emacsvox-org--agenda-tag-observer nil
  "Function collecting the individual tag edits made by Org in an agenda region.")

(defun emacsvox--advice-org-toggle-tag-around (original tag &rest arguments)
  "Observe TAG and the local result of ORIGINAL only during a group edit."
  (if (not emacsvox-org--agenda-tag-observer)
      (apply original tag arguments)
    (let ((observe emacsvox-org--agenda-tag-observer)
          (emacsvox-org--agenda-tag-observer nil)
          (before (org-get-tags nil t)))
      (prog1 (apply original tag arguments)
        (funcall observe tag (eq (car arguments) 'off) (not (equal before (org-get-tags nil t))))))))

(defun emacsvox-org--agenda-tag-region (original arguments)
  "Report changes from ORIGINAL, which has its own region and prompt handling."
  (let* ((changed 0) (unchanged 0) tag remove
         (outer (bound-and-true-p emacsvox--message-presenter))
         (emacsvox--message-presenter
          (lambda (args result)
            (cond ((equal (car args) "[s]et or [r]emove? ")
                   (emacsvox-org--submit-text
                    "s to set, r to remove" '(:role confirmation-request) 'notification)
                   t)
                  (outer (funcall outer args result)))))
         (emacsvox-org--agenda-tag-observer
          (lambda (name off edited)
            (setq tag name remove off)
            (if edited (cl-incf changed) (cl-incf unchanged)))))
    (cl-labels ((total ()
                  (if tag
                      (format "%s %s %s %d task%s"
                              (if remove "Removed" "Added") tag (if remove "from" "to")
                              changed (if (= changed 1) "" "s"))
                    "0 tags changed")))
      (prog1
          (condition-case err
              (apply #'funcall-interactively original arguments)
            ((quit error)
             (emacsvox-org--agenda-resignal err (and (> changed 0) (total)))))
        (emacsvox-org--agenda-edit-total (total) changed unchanged 'tags-changed)))))

(defun emacsvox--advice-org-agenda-set-tags-around (original &rest arguments)
  "Present the tag changes and honour Org's selection independently of other edits."
  (if (not (ems-interactive-p 'org-agenda-set-tags))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil)
          (emacsvox-org--agenda-source-command 'org-set-tags-command))
      (if (org-region-active-p)
          (emacsvox-org--agenda-tag-region original arguments)
        (let* ((marker (org-get-at-bol 'org-hd-marker))
               (before (emacsvox-org--agenda-source-tags marker)))
          (prog1 (apply original arguments)
            (let ((after (emacsvox-org--agenda-source-tags marker)))
              (emacsvox-org--present-agenda-task
               (emacsvox-org--agenda-tag-result before after)
               (unless (equal before after) 'tags-changed)))))))))

(defun emacsvox-org--agenda-archive-tag (command original arguments)
  "Follow Org's selection for COMMAND and report the archive tag change."
  (let ((emacsvox-org--agenda-source-command 'org-toggle-archive-tag))
    (emacsvox-org--agenda-edit
     command original arguments
     (lambda (marker) (and marker (member org-archive-tag (org-get-tags marker t)) t))
     'option-toggled
     (lambda (changed)
       (format "%d archive tag%s changed" changed (if (= changed 1) "" "s")))
     (lambda (changed _before after)
       (emacsvox-org--present-agenda-task
        (cond ((zerop changed) "Archive tag unchanged")
              (after "Archive tag added")
              (t "Archive tag removed"))
        (and (> changed 0) 'option-toggled))))))

(defun emacsvox-org--agenda-effort (marker)
  "Read the local effort at MARKER, including its source voice and masks."
  (when (and marker (marker-buffer marker))
    (org-with-point-at marker
      (when-let* ((block (org-get-property-block)))
        (goto-char (car block))
        (let ((case-fold-search t))
          (when (re-search-forward (org-re-property org-effort-property nil t) (cdr block) t)
            (emacsvox-org--agenda-source-text (match-beginning 3) (match-end 3))))))))

(defun emacsvox-org--agenda-property (command original arguments)
  "Confirm the requested effort or property name once for COMMAND."
  (let* ((effort (eq command 'org-agenda-set-effort))
         (action (if effort 'effort-changed 'property-changed))
         (emacsvox-org--agenda-source-command (if effort 'org-set-effort 'org-set-property)))
    (emacsvox-org--agenda-edit
     command original arguments
     (if effort #'emacsvox-org--agenda-effort
       (lambda (marker) (and marker (org-entry-properties marker 'standard))))
     action
     (lambda (changed)
       (format "%d %s set" changed
               (if effort (if (= changed 1) "effort" "efforts")
                 (if (= changed 1) "property" "properties"))))
     (lambda (changed _before after)
       (emacsvox-org--present-agenda-task
        (if effort (concat "Effort " after)
          (concat "Property " org-last-set-property (if (> changed 0) " set" " unchanged")))
        (and (> changed 0) action))))))

;;; Planning in a document or agenda

(declare-function emacsvox-org--present-source-task "emacsvox-org-tasks")

(defvar emacsvox-org--planning-entry nil
  "Function receiving the old and new dates for each task Org processes.")

(defun emacsvox-org--planning-bounds (deadline)
  "Find the scheduled date or DEADLINE in the current source entry."
  (save-match-data
    (save-excursion
      (unless (org-before-first-heading-p)
        (org-back-to-heading t)
        (forward-line 1)
        (when (and (org-at-planning-p)
                   (re-search-forward
                    (if deadline org-deadline-time-regexp org-scheduled-time-regexp)
                    (line-end-position) t))
          (cons (match-beginning 1) (match-end 1)))))))

(defun emacsvox-org--observe-planning (original &rest arguments)
  "Observe one date edit by ORIGINAL with ARGUMENTS inside Org's own loop."
  (if (not emacsvox-org--planning-entry)
      (apply original arguments)
    (let* ((record emacsvox-org--planning-entry)
           (emacsvox-org--planning-entry nil)
           (deadline (eq (cadr arguments) 'deadline))
           (old (emacsvox-org--planning-bounds deadline))
           (before (and old (buffer-substring-no-properties (car old) (cdr old))))
           (protection (and old (emacsvox-org--field-protection (car old) (cdr old)))))
      (prog1 (apply original arguments)
        (let ((now (emacsvox-org--planning-bounds deadline)))
          (when (and now protection)
            (emacsvox-org--protect-agenda-field (car now) (cdr now) protection))
          (funcall record before
                   (when now
                     (apply #'propertize
                            (emacsvox-org--agenda-source-text (car now) (cdr now))
                            protection))))))))

(defun emacsvox-org--agenda-plan (command original arguments)
  "Report dates changed by COMMAND via ORIGINAL and ARGUMENTS."
  (if (or emacsvox-org--planning-entry (not (ems-interactive-p command)))
      (apply original arguments)
    (let* ((agenda (derived-mode-p 'org-agenda-mode))
           (deadline (memq command '(org-agenda-deadline org-deadline)))
           (group (and (if agenda org-agenda-loop-over-headlines-in-active-region
                         org-loop-over-headlines-in-active-region)
                       (org-region-active-p)))
           (remove (equal (car arguments) '(4)))
           (emacsvox-speak-messages nil)
           (changed 0) (unchanged 0) before after
           (emacsvox-org--planning-entry
            (lambda (old new)
              (setq before old after new)
              (if (equal old new) (cl-incf unchanged) (cl-incf changed)))))
      (cl-flet ((total ()
                  (if (or deadline remove)
                      (format "%d %s%s %s" changed (if deadline "deadline" "schedule")
                              (if (= changed 1) "" "s") (if remove "removed" "set"))
                    (format "%d scheduled" changed))))
        (prog1
            (condition-case err
                (apply #'funcall-interactively original arguments)
              ((quit error)
               (emacsvox-org--agenda-resignal err (and group (> changed 0) (total)))))
          (cond
           (group (emacsvox-org--agenda-edit-total (total) changed unchanged 'planning-changed))
           ((> (+ changed unchanged) 0)
            (funcall (if agenda #'emacsvox-org--present-agenda-task
                       #'emacsvox-org--present-source-task)
                     (cond (after (concat (if deadline "Deadline " "Scheduled ") after))
                           (before (if deadline "Deadline removed" "Schedule removed"))
                           (t (if deadline "No deadline" "Not scheduled")))
                     (and (> changed 0) 'planning-changed)))))))))

(defun emacsvox-org--agenda-entry-time (_heading)
  "Read the timestamp or range at the row's date marker.
A heading may have several entries.  Its marker alone cannot identify
the date being edited."
  (when-let* ((entry (org-get-at-bol 'org-marker)) ((marker-buffer entry)))
    (org-with-point-at entry
      (save-match-data
        (when (or (org-at-date-range-p t) (org-at-timestamp-p 'lax))
          (emacsvox-org--agenda-source-text (match-beginning 0) (match-end 0)))))))

(defun emacsvox-org--agenda-adjust-time (command original arguments)
  "Use the new source date after COMMAND runs ORIGINAL with ARGUMENTS.
The agenda row can still show the original time until the next refresh."
  (let ((org-agenda-loop-over-headlines-in-active-region
         (and (eq command 'org-agenda-date-prompt)
              org-agenda-loop-over-headlines-in-active-region)))
    (emacsvox-org--agenda-edit
     command original arguments #'emacsvox-org--agenda-entry-time 'planning-changed
     (lambda (count) (format "%d date%s changed" count (if (= count 1) "" "s")))
     (lambda (changed _before after)
       (when after
         (emacsvox-org--present-agenda-task after (and (> changed 0) 'planning-changed)))))))

;;; Interactive agenda edits

(defun emacsvox-org--agenda-todo-command (target original arguments)
  "Read TARGET's final task state after calling ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (emacsvox-org--agenda-todo
     original arguments
     (and (eq target 'org-agenda-todo)
          org-agenda-loop-over-headlines-in-active-region (org-region-active-p)))))

(defun emacsvox-org--agenda-edit-command (target original arguments handler)
  "Let HANDLER report the selection edited by interactive TARGET.
Use the active selection's recorder for nested calls to ORIGINAL with ARGUMENTS."
  (cond
   ((eq (car emacsvox-org--agenda-edit-entry) target)
    (funcall (cdr emacsvox-org--agenda-edit-entry) original arguments))
   ((ems-interactive-p target)
    (funcall handler target original arguments))
   (t (apply original arguments))))

(defun emacsvox-org--agenda-bulk-result (original arguments)
  "Read Org's final count from ORIGINAL with ARGUMENTS, including skipped entries.
Toggling persistent marks re-enters the command and discards its return
value.  The last entry may also be gone when the operation finishes."
  (let* ((ems--interactive-fn-name nil)
         (emacsvox-org--marking-agenda t)
         (emacsvox-speak-messages nil)
         (outer emacsvox--message-presenter)
         processed summary
         (emacsvox--message-presenter
          (lambda (args result)
            (if (equal (car args) "Acted on %d entries%s%s")
                (setq processed (cadr args) summary result)
              (and outer (funcall outer args result))))))
    (prog1 (apply original arguments)
      (when summary
        (emacsvox-org--agenda-edit-total summary processed 0 'agenda-bulk-action)))))

(defun emacsvox-org--agenda-change
    (target original arguments action icon &optional fallback)
  "Report ACTION and ICON after interactive TARGET calls ORIGINAL with ARGUMENTS.
Read the entry by default.  With FALLBACK, use Org's message or that text."
  (cond
   ((not (eq ems--interactive-fn-name target)) (apply original arguments))
   ((eq target 'org-agenda-bulk-action)
    (emacsvox-org--agenda-bulk-result original arguments))
   (t
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1 (apply original arguments)
        (emacsvox-org--present-agenda-result
         action icon prior-message (and fallback t) fallback))))))

(provide 'emacsvox-org-agenda-editing)
;;; emacsvox-org-agenda-editing.el ends here
