;;; emacsvox-eat-activity.el --- Track actions across EAT application redraws  -*- lexical-binding: t; -*-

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

;; Keep the recognised display across keys, but retain an action only
;; until a matching result, cancellation or its original deadline.
;; Application readers return data. They never send keys or speak.

;;; Code:

(require 'emacsvox-eat-pager)
(require 'emacsvox-eat-finder)
(require 'emacsvox-eat-mixer)
(require 'emacsvox-eat-dialogue)
(require 'emacsvox-eat-patch)
(eval-when-compile (require 'cl-lib))

(defvar emacsvox-eat--navigation-timeout)
(defvar emacsvox-eat--completion-timeout)
(defvar emacsvox-eat--alternate-screen-output)
(defvar emacsvox-eat--alternate-screen-editing)
(defvar emacsvox-eat-verbosity)
(declare-function emacsvox-eat--diagnose-output "emacsvox-eat-output" (decision reason))
(declare-function emacsvox-eat--unconfirmed-entry "emacsvox-eat-core" (action))
(defconst emacsvox-eat--activity-view-timeout 3.0
  "Maximum association in seconds for a full application view repaint.")

(defconst emacsvox-eat--readers
  '((pager :selective t :launch emacsvox-eat--pager-open :track emacsvox-eat--pager-observe
           :interpret emacsvox-eat--pager-key :resolve emacsvox-eat--pager-resolve
           :describe emacsvox-eat--pager-describe :recover emacsvox-eat--pager-recover
           :expiry-reasons (page-incomplete scroll-unconfirmed)
           :explanations ((pager-page . "Page selected for speech")
                          (pager-line . "New line selected for speech")
                          (page-incomplete . "Page incomplete at the deadline")
                          (scroll-unconfirmed . "One-line scroll unconfirmed at the deadline")))
    (finder :label "Finder" :reason finder-choice
            :observe emacsvox-eat--finder-display :key emacsvox-eat--finder-key
            :result emacsvox-eat--finder-result :describe emacsvox-eat--finder-describe
            :resume-offset emacsvox-eat--finder-resume-offset
            :accepted-rows emacsvox-eat--finder-accepted-rows
            :explanations ((finder-choice . "Current match selected for speech")))
    (mixer :label "Mixer" :reason mixer-control :result emacsvox-eat--mixer-result
           :explanations ((mixer-control . "Control selected for speech")))
    (dialogue :label "Dialogue" :reason dialogue-control :result emacsvox-eat--dialogue-result
              :view-operations (accept cancel) :field-feedback t
              :explanations ((dialogue-control . "Dialogue control selected for speech")))
    (patch :label "Git staging" :reason staging-question :result emacsvox-eat--patch-result
           :view-operations (open accept cancel)
           :explanations ((staging-question . "Staging question selected for speech"))))
  "Ordered private readers.  A missing operation leaves that evidence unclaimed.")

(defun emacsvox-eat--reader-property (context property)
  "Look up PROPERTY for the reader that owns CONTEXT."
  (plist-get (cdr (assq (plist-get context :kind) emacsvox-eat--readers)) property))

(defun emacsvox-eat--reader-first (property &rest arguments)
  "Return the first reader claim for PROPERTY with ARGUMENTS."
  (catch 'claimed
    (dolist (reader emacsvox-eat--readers)
      (when-let* ((method (plist-get (cdr reader) property))
                  (result (apply method arguments)))
        (throw 'claimed result)))))

(defun emacsvox-eat--capturing-activity (screen)
  "Return the activity in SCREEN that owns all keys, including field edits."
  (when-let* ((activity (plist-get screen :activity))
              ((not (emacsvox-eat--reader-property activity :selective))))
    activity))

(defun emacsvox-eat--current-activity (screen)
  "Return the retained or pending application for orientation in SCREEN."
  (or (plist-get screen :activity) (plist-get (emacsvox-eat--tracked-action) :before)))

(defun emacsvox-eat--activity-label (activity)
  "Return the reader's short name for ACTIVITY."
  (or (plist-get activity :label) (emacsvox-eat--reader-property activity :label)))

(defun emacsvox-eat--reader-explanation (reason)
  "Return a reader's fixed explanation of REASON after the view has changed."
  (seq-some (lambda (reader) (alist-get reason (plist-get (cdr reader) :explanations)))
            emacsvox-eat--readers))

(defun emacsvox-eat--expired-reason-p (reason)
  "Whether REASON explains an action that expired, even after a fallback."
  (or (eq reason 'activity-unconfirmed)
      (seq-some (lambda (reader) (memq reason (plist-get (cdr reader) :expiry-reasons)))
                emacsvox-eat--readers)))

(defun emacsvox-eat--reader-context (screen)
  "Use the retained activity or recover one from SCREEN for explicit review."
  (or (emacsvox-eat--current-activity screen)
      (and (plist-get screen :size) (plist-get screen :alternate-screen)
           (emacsvox-eat--reader-first :recover screen))))

(defun emacsvox-eat--begin-activity-action (activity operation &optional edit count)
  "Wait for OPERATION in ACTIVITY, optionally verifying EDIT of COUNT keys."
  (emacsvox-eat--start-reader-plan
   (list :before activity :operation operation :edit edit :count count
         :timeout (cond ((or (eq operation 'view)
                             (memq operation (emacsvox-eat--reader-property activity :view-operations)))
                         'view)
                        ((memq operation '(launch edit)) 'completion))
         :expiry (unless (eq operation 'launch) 'activity-unconfirmed))))

(defun emacsvox-eat--activity-expired (action)
  "Retain the reason for expiring ACTION and finish a deferred entry."
  (when-let* ((reason (plist-get action :expiry)))
    (emacsvox-eat--diagnose-output 'retained reason))
  (emacsvox-eat--unconfirmed-entry action))

(defun emacsvox-eat--start-reader-plan (plan)
  "Arm a reader PLAN after successful input."
  (let ((delay (pcase (plist-get plan :timeout)
                 ('completion emacsvox-eat--completion-timeout)
                 ('view emacsvox-eat--activity-view-timeout)
                 (_ emacsvox-eat--navigation-timeout))))
    (emacsvox-eat--schedule-activity plan delay #'emacsvox-eat--activity-expired)
    (when-let* ((waiting (plist-get plan :waiting)))
      (emacsvox-eat--diagnose-output 'waiting waiting))))

(defun emacsvox-eat--navigation-plan (screen event action direction count)
  "Check EVENT with ACTION, DIRECTION and COUNT against readers of SCREEN."
  (when-let* ((plan (emacsvox-eat--reader-first :interpret screen event action direction count))
              (before (plist-get plan :before))
              ((or (plist-get before :direct)
                   (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output
                                                    (plist-get before :area)))))
    plan))

(defun emacsvox-eat--tracked-result (screen)
  "Check SCREEN against the original action, even before a second key."
  (when-let* ((action (emacsvox-eat--tracked-action))
              (now (float-time))
              ((< now (plist-get action :deadline)))
              (method (emacsvox-eat--reader-property (plist-get action :before) :resolve)))
    (funcall method action screen now)))

(defun emacsvox-eat--track-activity (old new)
  "Check every redraw from OLD to NEW against the active reader and its key."
  (let* ((action (emacsvox-eat--tracked-action))
         (context (or (plist-get action :before) (plist-get old :activity)
                      (plist-get old :reader-hint)))
         (track (emacsvox-eat--reader-property context :track))
         (change (and track (funcall track old new action (float-time) emacsvox-eat--navigation-timeout))))
    (when (plist-get change :cancel) (emacsvox-eat--cancel-activity-action))
    (when-let* ((evidence (plist-get change :evidence)))
      (emacsvox-eat--record-action-evidence action evidence))
    (dolist (key '(:activity :reader-hint))
      (when-let* ((value (plist-get change key)))
        (setq new (plist-put new key value))))
    new))

(defun emacsvox-eat--settled-reply (screen)
  "Check SCREEN for a shell reply, including an unsuccessful launch."
  (let* ((action (emacsvox-eat--tracked-action))
         (origin (plist-get action :origin))
         (launch (and (eq (plist-get action :operation) 'open)
                      (plist-get origin :alternate-screen) origin))
         (reply (emacsvox-eat--alternate-reply screen launch)))
    (when (and launch reply) (emacsvox-eat--cancel-activity-action))
    reply))

(defun emacsvox-eat--activity-output-p (activity)
  "Whether ACTIVITY may present automatic results in this terminal."
  (and (or (plist-get activity :direct)
           (emacsvox-eat--alternate-feedback-p emacsvox-eat--alternate-screen-output (plist-get activity :area)))
       (not (eq emacsvox-eat-verbosity 'terse))))

(defun emacsvox-eat--activity-key (activity event action direction count)
  "Classify COUNT copies of EVENT with ACTION and DIRECTION in ACTIVITY."
  (let ((operation
         (if-let* ((method (emacsvox-eat--reader-property activity :key)))
             (funcall method activity event action direction)
           (pcase (plist-get activity :kind)
             ('patch
              (cond ((memq event '(3 7)) 'cancel)
                    ((or (eq action 'submit) (and (characterp event) (>= event 32))) 'accept)))
             ('dialogue (emacsvox-eat--dialogue-operation activity event action direction))
             ('mixer (emacsvox-eat--mixer-operation event direction))))))
    (if operation
        (emacsvox-eat--when-delivered #'emacsvox-eat--begin-activity-action
                                     activity operation action count)
      (emacsvox-eat--cancel-activity-action))
    operation))

(defun emacsvox-eat--calling-shell (screen)
  "Identify the shell in SCREEN without saving its command.
Keep the prompt, the submitted row number and a fingerprint of that row.
Require the same command and prompt before speaking intervening results."
  (when-let* ((rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              (line (nth row rows))
              (pattern (rx string-start (group (*? anything) (any "$#%❯") (+ blank)) (not blank)))
              ;; Screen can pad earlier output to the full terminal width.
              ;; Prefer the current command before trying a wrapped one.
              (first (or (and (string-match-p pattern line) line)
                         (when-let* (((> row 0)) (prior (nth (1- row) rows)))
                           (and (= (string-width prior) (car (plist-get screen :size)))
                                (or (not (string-blank-p line)) (not (string-suffix-p " " prior)))
                                prior))))
              ((string-match pattern first))
              (prompt (match-string 1 first))
              ((emacsvox-eat--alternate-prompt-consistent-p prompt (seq-take rows row))))
    ;; Bash can move to the next empty row after filling the last
    ;; column. The returning prompt can occupy that same empty row.
    (if (and (zerop (plist-get screen :cursor-column)) (string-blank-p line))
        (list :prompt prompt :row (1- row) :fingerprint (secure-hash 'sha256 first))
      (list :prompt prompt :row row :fingerprint (secure-hash 'sha256 line)))))

(defun emacsvox-eat--commit-submission (screen prompt input)
  "Begin the reply to a delivered command in SCREEN.
PROMPT identifies a clear.  Visible INPUT can suggest an application."
  (let ((alternate (plist-get screen :alternate-screen))
        (plan (unless (or prompt emacsvox-eat--submitted-paste emacsvox-eat--paste-echo)
                (emacsvox-eat--reader-first :launch screen input))))
    (cond
     (prompt (emacsvox-eat--expect-shell-reply screen prompt))
     (plan (emacsvox-eat--start-reader-plan plan))
     (t
      (unless (or emacsvox-eat--submitted-paste emacsvox-eat--paste-echo) (emacsvox-eat--remember-caller screen))
      (when alternate (emacsvox-eat--expect-shell-reply screen))))))

(defun emacsvox-eat--remember-caller (screen)
  "Remember a possible calling shell before SCREEN scrolls or clears.
This cannot identify a particular application or confirm it started."
  (when-let* ((parent (emacsvox-eat--calling-shell screen)))
    (emacsvox-eat--begin-activity-action
     (list :area (emacsvox-eat--application-area screen) :parent parent
           :direct (not (plist-get screen :alternate-screen))) 'launch)))

(defun emacsvox-eat--resumed-field (old new activity operation)
  "Locate a restored prompt drawn over the old application.
Check the exact prefix in OLD, the known calling prompt and the cursor
in NEW. Retain the offset while typing at this prompt. OPERATION must
be a cancellation for the first such redraw of ACTIVITY."
  (when-let* ((row (plist-get new :cursor-row))
              ((not (eq (plist-get new :cursor-type) :invisible)))
              ((equal (plist-get old :size) (plist-get new :size)))
              (prior (nth row (plist-get old :rows)))
              (line (nth row (plist-get new :rows)))
              (continued
               (or (and (eql row (plist-get old :cursor-row)) (plist-get old :shell-start))
                   (when-let* (((eq operation 'cancel))
                               (prompt (plist-get (plist-get activity :parent) :prompt))
                               (cut (cond
                                     ((when-let* ((method (emacsvox-eat--reader-property activity :resume-offset)))
                                        (funcall method activity old row)))
                                     ((and (string-match-p (rx string-start "└" (+ "─") "┘"
                                                              string-end) prior)
                                           (string-suffix-p "─┘" line)) 0))))
                     (cons cut prompt))))
              (cut (car continued))
              ((<= cut (length prior)))
              (prefix (concat (substring prior 0 cut) (cdr continued)))
              ((string-prefix-p prefix line))
              ((or (plist-get old :shell-start)
                   (= (string-width prefix) (plist-get new :cursor-column)))))
    continued))

(defun emacsvox-eat--activity-return (activity screen operation)
  "Confirm the calling shell's result in SCREEN after OPERATION in ACTIVITY."
  (when-let* ((parent (plist-get activity :parent))
              (prompt (emacsvox-eat--alternate-prompt (emacsvox-eat--dialogue-shell-view screen)))
              ((equal prompt (plist-get parent :prompt)))
              (rows (plist-get screen :rows))
              (row (plist-get parent :row))
              (end (plist-get screen :cursor-row))
              ((or (< row end) (eq (plist-get activity :kind) 'patch)
                   ;; A dialogue opened at the bottom can restore the
                   ;; original prompt there after the command scrolls.
                   (and (eq (plist-get activity :kind) 'dialogue)
                        (= row end (1- (plist-get (plist-get activity :area) :bottom)))))))
    (let* ((line (nth row rows))
           (results
            (cond
             ;; Earlier hunks and answers are still in the transcript.
             ((eq (plist-get activity :kind) 'patch) nil)
             ;; A field can return its answer in clear text, even
             ;; when the application masked every key in the box.
             ((or (plist-get screen :shell-start) (plist-get activity :field-row)) nil)
             ((equal (secure-hash 'sha256 line) (plist-get parent :fingerprint))
              (emacsvox-eat--list-slice rows (1+ row) end))
             ((and (eq operation 'accept)
                   (when-let* ((method (emacsvox-eat--reader-property activity :accepted-rows))
                               (answer (nth (1- end) rows)))
                     (funcall method activity (string-trim-right (emacsvox-eat--application-tail answer)))))))))
      (list :prompt prompt :output (and results (emacsvox-eat--bounded-output results))))))

(defun emacsvox-eat--activity-box (old new activity operation)
  "Get the prior dialogue bounds for OPERATION in ACTIVITY from OLD and NEW.
Git can echo a single answer and draw the next question or prompt
in one update.  Include that cell before verifying the old drawing."
  (when (plist-get new :alternate-screen)
    (let ((box (plist-get old :dialogue-remains)))
      (cond
       ((not box) (emacsvox-eat--dialogue-limits old new activity operation))
       ((and (eq operation 'accept) (eq (plist-get activity :kind) 'patch)
             (not (or (plist-get activity :incomplete) (plist-get activity :answered)))
             (< (plist-get old :cursor-row) (plist-get new :cursor-row)))
        (let* ((i (1+ (- (plist-get old :cursor-row) (car box))))
               (limit (and (> i 0) (nth i box))))
          (when (and limit (= limit (plist-get old :cursor-column)))
            (setq box (copy-sequence box))
            (setf (nth i box) (1+ limit)))
          box))
       (t box)))))

(defun emacsvox-eat--observe-activity (old new eligible)
  "Return NEW with the recognised activity after OLD.
ELIGIBLE permits starting an opening announcement. The application
continues to own its display when automatic feedback is disabled."
  ;; The calling row and cursor offsets are relative to the previous
  ;; size. No action, including a pending return, can outlive a resize.
  (when (and emacsvox-eat--activity-action (not (equal (plist-get old :size) (plist-get new :size))))
    (emacsvox-eat--interrupt-activity-action))
  (let* ((prior (emacsvox-eat--capturing-activity old))
         (operation (plist-get emacsvox-eat--activity-action :operation))
         (entry (plist-get emacsvox-eat--activity-action :entry))
         (origin (plist-get emacsvox-eat--activity-action :before))
         (area (emacsvox-eat--application-area new))
         (previous (and prior (emacsvox-eat--same-area-p (plist-get prior :area) area)
                        (equal (plist-get old :size) (plist-get new :size)) prior))
         (resumed (and (or prior (plist-get old :shell-start))
                       (emacsvox-eat--resumed-field old new prior operation)))
         (box (emacsvox-eat--activity-box old new prior operation))
         (remains (emacsvox-eat--dialogue-remains old new box area))
         ;; Git can overwrite part of an earlier box on the question row.
         ;; Allow the wider reading only with an actual staging display.
         (patch-limits
          (or remains
              (and (plist-get old :dialogue-remains)
                   (or (eq operation 'launch) (eq (plist-get previous :kind) 'patch))
                   (emacsvox-eat--dialogue-remains old new box area 'question))))
         (current (unless (or resumed (plist-get new :activity)
                              (emacsvox-eat--tracked-action))
                    (or (emacsvox-eat--reader-first :observe new area)
                        (emacsvox-eat--mixer-display new area)
                        (emacsvox-eat--dialogue-display new area previous)
                        (and (not patch-limits) (or box (plist-get previous :obscured))
                             (emacsvox-eat--obscured-patch old new area box))
                        (when (or (not box) patch-limits)
                          (emacsvox-eat--patch-display
                           (emacsvox-eat--dialogue-shell-view new patch-limits) area
                           (and (eq (plist-get previous :kind) 'patch)
                                (eq (plist-get old :alternate-screen) (plist-get new :alternate-screen))
                                previous)
                           (and (eq operation 'launch) (plist-get origin :parent)) operation)))))
         (continuing (and prior current (eq (plist-get prior :kind) (plist-get current :kind))))
         (same (and continuing previous)))
    (when resumed (setq new (plist-put new :shell-start resumed)))
    (when-let* ((limits (cond ((not current) remains)
                              ((eq (plist-get current :kind) 'patch) patch-limits)))
                (width (car (plist-get new :size)))
                ((seq-some (lambda (cut) (< cut width)) (cdr limits))))
      (setq new (plist-put new :dialogue-remains limits)))
    (cond
     (current
      (let* ((caller (cond (same prior)
                           ((and (eq operation 'launch)
                                 (emacsvox-eat--same-window-p (plist-get origin :area) area))
                            origin)))
             (direct (and (not (or (plist-get area :window) (plist-get area :layout)))
                          (or (plist-get caller :direct)
                              (and continuing (plist-get prior :direct))
                              (and old (not (plist-get old :alternate-screen))))))
             (parent (plist-get caller :parent))
             (activity (append current (list :area area :direct direct :parent parent))))
        (emacsvox-eat--cancel-submission)
        (unless same
          (emacsvox-eat--cancel-activity-action)
          (when (and eligible (not emacsvox-eat--interaction-interrupted) (not prior)
                     (not (or emacsvox-eat--paste-echo emacsvox-eat--paste-ended-at))
                     (emacsvox-eat--activity-output-p activity))
            (emacsvox-eat--begin-activity-action activity 'open)
            (when entry (setf (plist-get emacsvox-eat--activity-action :entry) t))))
        (plist-put new :activity activity)))
     ((or prior (memq operation '(accept cancel)))
      (unless (memq operation '(accept cancel)) (emacsvox-eat--cancel-activity-action))
      (plist-put new :activity-exit t))
     (t new))))

(defun emacsvox-eat--finish-activity-return (screen)
  "Check the original action and caller at speech time, after SCREEN settles."
  (when-let* ((action emacsvox-eat--activity-action)
              (op (plist-get action :operation))
              ((memq op '(accept cancel)))
              ((< (float-time) (plist-get action :deadline)))
              (before (plist-get action :before))
              ((emacsvox-eat--activity-output-p before))
              ((emacsvox-eat--same-window-p (plist-get before :area) (emacsvox-eat--application-area screen)))
              (result (emacsvox-eat--activity-return before screen op)))
    (emacsvox-eat--cancel-activity-action)
    result))

(defun emacsvox-eat--control-result (action activity)
  "Resolve ACTION for an application control in ACTIVITY."
  (when-let* ((before (plist-get action :before))
              ((eq (plist-get before :kind) (plist-get activity :kind)))
              (method (emacsvox-eat--reader-property activity :result)))
    (cond
     ((not (emacsvox-eat--activity-output-p activity)) '(:outcome quiet))
     ((or (plist-get activity :incomplete) (plist-get action :partial))
      '(:outcome waiting))
     ((when-let* ((text (funcall method before activity (plist-get action :operation))))
        (list :outcome 'results
              :results (list (list 'selection (emacsvox-eat--reader-property activity :reason) text)))))
     (t '(:outcome waiting)))))

(defun emacsvox-eat--resolve-activity (screen)
  "Resolve a settled SCREEN, consuming only confirmed or quiet actions.
A nil return permits generic feedback.  A waiting result reserves the
change without extending the deadline."
  (when-let* ((action emacsvox-eat--activity-action)
              ((< (float-time) (plist-get action :deadline)))
              (result (if (emacsvox-eat--tracked-action)
                          (emacsvox-eat--tracked-result screen)
                        (emacsvox-eat--control-result action (plist-get screen :activity)))))
    (when (memq (plist-get result :outcome) '(results quiet))
      (emacsvox-eat--cancel-activity-action))
    result))

(provide 'emacsvox-eat-activity)
;;; emacsvox-eat-activity.el ends here
