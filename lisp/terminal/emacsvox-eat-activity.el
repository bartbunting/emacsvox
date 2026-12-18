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

(defun emacsvox-eat--begin-activity-action (activity operation &optional edit count)
  "Wait for OPERATION in ACTIVITY, optionally verifying EDIT of COUNT keys."
  (let ((delay (pcase operation
                  ('view emacsvox-eat--activity-view-timeout)
                  ('open (if (eq (plist-get activity :kind) 'patch)
                             emacsvox-eat--activity-view-timeout
                           emacsvox-eat--navigation-timeout))
                  ((or 'accept 'cancel)
                   (if (memq (plist-get activity :kind) '(dialogue patch))
                       emacsvox-eat--activity-view-timeout
                     emacsvox-eat--navigation-timeout))
                  ((or 'launch 'edit) emacsvox-eat--completion-timeout)
                  (_ emacsvox-eat--navigation-timeout))))
    (emacsvox-eat--schedule-activity
     (list :before activity :operation operation :edit edit :count count
           :expiry (unless (eq operation 'launch) 'activity-unconfirmed))
     delay #'emacsvox-eat--activity-expired)))

(defun emacsvox-eat--activity-expired (action)
  "Retain the reason for expiring ACTION and finish a deferred entry."
  (when-let* ((reason (plist-get action :expiry)))
    (emacsvox-eat--diagnose-output 'retained reason))
  (emacsvox-eat--unconfirmed-entry action))

(defun emacsvox-eat--begin-pager-action (screen area timeout &optional filename direction)
  "Associate a document in AREA of SCREEN with a fixed TIMEOUT.
FILENAME suggests a launch.  DIRECTION requests a line instead of a page."
  (let ((plan (emacsvox-eat--pager-plan screen area filename direction)))
    (emacsvox-eat--schedule-activity plan timeout #'emacsvox-eat--activity-expired)
    (emacsvox-eat--diagnose-output 'waiting (plist-get plan :waiting))))

(defun emacsvox-eat--pending-page-result (screen)
  "Check the pending action against SCREEN, including before a second key."
  (when-let* ((action (emacsvox-eat--pending-document)))
    (emacsvox-eat--pager-result action (plist-get action :origin) screen (float-time))))

(defun emacsvox-eat--observe-document (old new)
  "Maintain document identity and pending evidence across OLD and NEW."
  (let* ((action (emacsvox-eat--pending-document))
         (area (emacsvox-eat--continuing-pager old new action)))
    (when action
      (pcase (emacsvox-eat--pager-update action old new area)
        ('cancel (emacsvox-eat--cancel-activity-action))
        ('cleared (setf (plist-get action :prompt-cleared) t))))
    (cond
     (area (plist-put new :pager area))
     ((or (plist-get old :pager) (plist-get old :pager-resize))
      (emacsvox-eat--resize-pager old new (float-time) emacsvox-eat--navigation-timeout))
     (t new))))

(defun emacsvox-eat--settled-reply (screen)
  "Check SCREEN for a shell reply, including an unsuccessful launch."
  (let* ((action (emacsvox-eat--pending-document))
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
         (pcase (plist-get activity :kind)
           ('patch
            (cond ((memq event '(3 7)) 'cancel)
                  ((or (eq action 'submit) (and (characterp event) (>= event 32))) 'accept)))
           ('dialogue (emacsvox-eat--dialogue-operation activity event action direction))
           ('mixer (emacsvox-eat--mixer-operation event direction))
           ('finder
            (cond
             ((eq action 'submit) 'accept)
             ((memq event '(escape 27 3 7)) 'cancel)
             ((or (memq direction '(up down)) (memq event '(14 16 prior next))) 'move)
             ((or action (and (characterp event) (>= event 32))) 'edit))))))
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

(defun emacsvox-eat--commit-submission (screen prompt file)
  "Begin the reply to a delivered command in SCREEN.
PROMPT identifies a clear.  FILE identifies a possible opening document."
  (let ((alternate (plist-get screen :alternate-screen)))
    (cond
     (prompt (emacsvox-eat--expect-shell-reply screen prompt))
     (file
      (emacsvox-eat--begin-pager-action
       screen (emacsvox-eat--application-area screen (not alternate))
       emacsvox-eat--completion-timeout file))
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
                                     ((and (eq (plist-get activity :kind) 'finder)
                                           (plist-get activity :field)
                                           (eql row (plist-get old :cursor-row)))
                                      (emacsvox-eat--column-index prior (plist-get old :cursor-column)))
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
             ;; Screen without alternate buffer support can print the
             ;; result beside the old query. Require the actual output.
             ((and (eq operation 'accept) (plist-get activity :choice)
                   (equal (string-trim-right (emacsvox-eat--application-tail (nth (1- end) rows)))
                          (concat "> " (substring (plist-get activity :field) 0
                                                  (plist-get activity :point))
                                  (plist-get activity :choice))))
              (list (plist-get activity :choice))))))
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
  (let* ((prior (plist-get old :activity))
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
         (current (unless (or resumed (plist-get new :pager)
                              (emacsvox-eat--pending-document))
                    (or (emacsvox-eat--finder-display new area)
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

(defun emacsvox-eat--activity-result (activity)
  "Return a confirmed change in ACTIVITY, consuming only the matching action."
  (when-let* ((action emacsvox-eat--activity-action)
              ((< (float-time) (plist-get action :deadline)))
              (before (plist-get action :before))
              ((not (plist-get activity :incomplete)))
              ((not (plist-get action :partial)))
              ((eq (plist-get before :kind) (plist-get activity :kind)))
              ((emacsvox-eat--activity-output-p activity))
              (op (plist-get action :operation))
              (text (pcase (plist-get activity :kind)
                      ('dialogue (emacsvox-eat--dialogue-result before activity op))
                      ('patch (emacsvox-eat--patch-result before activity op))
                      ('mixer (emacsvox-eat--mixer-result before activity op))
                      ('finder (emacsvox-eat--finder-result before activity op)))))
    (emacsvox-eat--cancel-activity-action)
    text))

(provide 'emacsvox-eat-activity)
;;; emacsvox-eat-activity.el ends here
