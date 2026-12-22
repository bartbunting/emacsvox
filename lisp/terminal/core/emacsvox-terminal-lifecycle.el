;;; emacsvox-terminal-lifecycle.el --- Follow applications across terminal redraws  -*- lexical-binding: t; -*-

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

;; Decide what can survive an application change from the supplied
;; observations. Keep inputs read-only. Activity dispatches the readers
;; and applies the decisions to the live terminal.

;;; Code:

(require 'emacsvox-terminal-area)
(require 'emacsvox-terminal-coverage)
(require 'emacsvox-terminal-prompt)

(defun emacsvox-terminal--feedback-expiry (boundary)
  "Return the groups of retained feedback invalidated by BOUNDARY.
A key replaces only the previous decision.  A pane or screen change
can still explain the move.  A protected send must remove all content
but can keep the time of the last bell."
  (pcase-exhaustive boundary
    ('input '(decision))
    ('profile '(decision focus))
    ((or 'pane 'screen) '(focus change))
    ('protected '(decision focus change metadata))
    ('process '(decision focus change metadata bell))))

(defun emacsvox-terminal--entry-deferred-p (action)
  "Whether ACTION is holding back a screen entry announcement."
  (not (null (plist-get action :on-entry-timeout))))

(defun emacsvox-terminal--pending-response (action submission input after-input)
  "Identify the outstanding request before Stop or review.
ACTION describes an application and SUBMISSION marks a shell reply.
INPUT identifies an outstanding key or change of view.  AFTER-INPUT
alone can be a stale input marker throughout a running pane command.
Return only a category, without retaining screen or command text."
  (cond
   (input input)
   ((and action (not (eq (plist-get action :operation) 'launch))) 'application)
   ((emacsvox-terminal--entry-deferred-p action) 'entry)
   ((and action (not (plist-get action :streaming))) 'launch)
   ((plist-get submission :interrupt-prompt) 'prompt)
   ((plist-get submission :running-prompt) 'running)
   (submission 'reply)
   (after-input 'input)))

(defun emacsvox-terminal--interruption-subject (boundary response previous &optional report output)
  "Name the feedback lost at BOUNDARY, giving an explicit RESPONSE priority.
REPORT identifies a delayed program report.  OUTPUT marks pending output.
A shell can retain launch and input markers after a reply.  Any PREVIOUS
decision since the key is stronger evidence than those markers."
  (cond
   ((and response (not (memq response '(running launch reply input)))
         ;; The new position is the answer to a window request.
         (not (and (eq boundary 'pane) (eq response 'window))))
    response)
   (report)
   ((and output (memq boundary '(focus origin))) 'output)
   ((and (not previous) (memq response '(launch reply input))) response)))

(defun emacsvox-terminal--interruption-expiry (boundary &optional response)
  "Return the groups of pending work to release in order at BOUNDARY.
For Stop and review, RESPONSE distinguishes an unanswered request
from a running command.  Retire the possible caller of a new
application without losing the command's output.  A resize invalidates
the application's action.  The shell checks its own row continuity."
  (pcase-exhaustive boundary
    ((or 'stop 'review)
     (pcase response
       ('running '(report prefix caller))
       ('nil '(report prefix caller input))
       (_ '(block burst automatic input))))
    ('status '(report))
    ('resize '(activity))
    ('pane '(input burst prompt row))
    ('focus '(profile input automatic))
    ('origin '(automatic input burst))
    ;; Record an eligible burst as discarded before clearing its evidence.
    ('pause '(automatic burst input profile row block))))

(defun emacsvox-terminal--caller-matches-p (caller activity)
  "Whether CALLER can resume after ACTIVITY in the same area.
A missing window identity cannot stand in for a numbered window."
  (let ((source (plist-get caller :area))
        (target (plist-get activity :area)))
    (and source target
         (equal (plist-get source :window) (plist-get target :window))
         (emacsvox-terminal--same-area-p source target))))

(defun emacsvox-terminal--with-caller (activity caller)
  "Attach CALLER to a confirmed ACTIVITY in the same area.
Keep the input context alone, without the submission or old display."
  (when (emacsvox-terminal--caller-matches-p caller activity)
    (plist-put (copy-sequence activity) :return-to caller)))

(defun emacsvox-terminal--child-result (action result)
  "Keep the caller when ACTION confirms a child display in RESULT.
A submission starts in an input field. A launch already knows its
shell. Further navigation can inherit the original caller."
  (if-let* ((activity (plist-get result :activity))
            (caller (pcase (plist-get action :operation)
                      ('submit (plist-get action :before))
                      ('open (plist-get action :return-to))
                      (_ (let ((origin (plist-get action :origin)))
                           (plist-get (plist-get origin :activity) :return-to)))))
            (child (emacsvox-terminal--with-caller activity caller)))
      (plist-put (copy-sequence result) :activity child)
    result))

(defun emacsvox-terminal--continue-child (old new activity)
  "Carry a confirmed caller across a redraw of ACTIVITY from OLD to NEW."
  (let ((prior (plist-get old :activity)))
    (or (and (eq (plist-get prior :kind) (plist-get activity :kind))
             (equal (plist-get old :size) (plist-get new :size))
             (equal (plist-get old :generation) (plist-get new :generation))
             (emacsvox-terminal--with-caller activity (plist-get prior :return-to)))
        activity)))

(defun emacsvox-terminal--return-plan (screen)
  "Request confirmation of the caller when leaving the activity on SCREEN."
  (when-let* ((activity (plist-get screen :activity))
              (caller (plist-get activity :return-to))
              ((emacsvox-terminal--caller-matches-p caller activity)))
    (list :before caller :origin screen :operation 'return :track t :timeout 'completion)))

(defun emacsvox-terminal--selection-token (current previous area now)
  "Return (IDENTITY . START-TIME) for uninterrupted focus in AREA at NOW.
PREVIOUS must already match the reader and size of CURRENT. Reuse
the same object only across complete observations. Returning to a
selection after a gap or switch starts a new sequence."
  (when-let* ((id (plist-get current :selection-id))
              ((not (plist-get current :incomplete))))
    (or (and (equal area (plist-get previous :area))
             (equal id (plist-get previous :selection-id))
             (plist-get previous :selection-token))
        (cons id now))))

(defun emacsvox-terminal--stable-selection-since (action activity)
  "Return the start of a stable selection in ACTIVITY after ACTION.
Changing measurements can update the result without postponing it.
Keep the normal redraw delay while still on the starting item."
  (when-let* ((token (plist-get activity :selection-token)))
    (when (pcase (plist-get action :operation)
            ('open t)
            ('move (not (equal (car token) (plist-get (plist-get action :before) :selection-id)))))
      (cdr token))))

(defun emacsvox-terminal--resizing-control (old new area prior now timeout)
  "Remember PRIOR from NOW for TIMEOUT seconds during a resize of AREA.
A resize can hide the heading or footer before NEW is complete.
A direct control can recover its shell prompt. A numbered window
can only confirm that the same selection was already announced.
The next key clears any unused hint."
  (unless (or (plist-get area :layout) (plist-get old :layout)
              (plist-get new :mux-control) (plist-get new :activity)
              (plist-get new :reader-hint) (plist-get new :reader-field))
    (let* ((hint (plist-get old :reader-hint))
           (deadline (emacsvox-terminal--redraw-deadline
                      old new now timeout (plist-get hint :deadline)))
           (source (plist-get prior :area))
           (window (or (plist-get source :window) (plist-get hint :window)))
           (visible (plist-get area :window)))
      (cond
       ((or (not deadline) (and visible (not (equal visible window)))) nil)
       ((and (not (equal (plist-get old :size) (plist-get new :size)))
             (or (plist-get prior :direct)
                 (and (plist-get prior :selection-id)
                      (emacsvox-terminal--alternate-feedback-p 'automatic source))))
        (list :kind (plist-get prior :kind) :control t :direct (plist-get prior :direct)
              :window window :selection-id (plist-get prior :selection-id)
              :parent (when-let* (((plist-get prior :direct))
                                  (prompt (plist-get (plist-get prior :parent) :prompt)))
                        (list :prompt prompt))
              :deadline deadline))
       ((and (plist-get hint :control) (plist-get hint :deadline)) hint)))))

(defun emacsvox-terminal--control-history (old new prior action now timeout)
  "Find which facts from OLD can help recognise a control in NEW.
PRIOR is the last control that owned input. A reader may use it as
:previous only in the same area at the same size. A hint retained
from NOW for TIMEOUT seconds can confirm identity after a resize,
but carries no row positions or pending keys."
  (let* ((area (emacsvox-terminal--application-area new))
         (same-process (equal (plist-get old :generation) (plist-get new :generation)))
         (same-size (and same-process (equal (plist-get old :size) (plist-get new :size))))
         (prior (and same-process prior))
         (previous (and prior same-size (emacsvox-terminal--same-area-p (plist-get prior :area) area) prior))
         (operation (and same-size (plist-get action :operation))))
    (list :area area :prior prior :previous previous :operation operation
          :interrupt (and action (not same-size) (emacsvox-terminal--interruption-expiry 'resize))
          :launch (and (eq operation 'launch) (plist-get action :before))
          :direct-entry (and same-process old (not (plist-get old :alternate-screen)))
          :hint (and (not previous) (or prior (plist-get old :reader-hint))
                     (emacsvox-terminal--resizing-control old new area prior now timeout)))))

(defun emacsvox-terminal--control-transition (history current observed-at)
  "Decide how CURRENT changes the control described by HISTORY.
OBSERVED-AT is nil when automatic feedback is ineligible. A recognised
control still owns its keys. Return :cancel to drop the pending key,
:open to start feedback or :exit to check for a returning caller.
On exit only an accept or cancel can still confirm that return."
  (let ((prior (plist-get history :prior))
        (hint (plist-get history :hint)))
    (if current
        (let* ((area (plist-get history :area))
               (launch (plist-get history :launch))
               (kind (plist-get current :kind))
               (continuing (and prior (eq kind (plist-get prior :kind))))
               (same (and continuing (plist-get history :previous)))
               (recovered (and (eq kind (plist-get hint :kind))
                               (equal (plist-get hint :window) (plist-get area :window)) hint))
               (caller (or same recovered
                           (and launch (emacsvox-terminal--same-window-p (plist-get launch :area) area) launch)))
               (direct (and (not (or (plist-get area :window) (plist-get area :layout)))
                            (or (plist-get caller :direct)
                                (and continuing (plist-get prior :direct))
                                (plist-get history :direct-entry))))
               (token (and observed-at (emacsvox-terminal--selection-token current same area observed-at)))
               (previous-id (plist-get recovered :selection-id)))
          (list :activity (append current (when token (list :selection-token token))
                                  (list :area area :direct direct :parent (plist-get caller :parent)))
                :cancel (not same)
                :open (and observed-at (not prior) (or (not recovered) (not (null previous-id))))
                :previous-selection previous-id))
      (let ((returning (memq (plist-get history :operation) '(accept cancel))))
        (when (or prior returning hint)
          (list :exit (and (or prior returning) t)
                :cancel (and prior (not returning)) :hint hint))))))

(defun emacsvox-terminal--selection-outcome (action activity)
  "Return a pending or quiet outcome for ACTION before asking ACTIVITY.
After a resize the heading may return before the selected row.
Check the complete selection before suppressing a repeated reading."
  (cond
   ;; A queued refresh can settle after the key. Each redraw builds a
   ;; new activity, even when it shows the same selection and figures.
   ((or (plist-get activity :incomplete) (plist-get action :partial)
        (and (eq (plist-get action :operation) 'move)
             (eq (plist-get action :before) activity)))
    '(:outcome waiting))
   ((and (plist-get action :previous-selection)
         (equal (plist-get action :previous-selection) (plist-get activity :selection-id)))
    '(:outcome quiet))))

(defun emacsvox-terminal--shell-return (caller screen)
  "Confirm CALLER's exact visible shell prompt on SCREEN."
  (when-let* (((emacsvox-terminal--same-area-p (plist-get caller :area) (emacsvox-terminal--application-area screen)))
              (prompt (emacsvox-terminal--alternate-prompt screen))
              ((equal prompt (plist-get caller :prompt))))
    (list :outcome 'results :results (list (list 'prompt 'ready prompt)))))

(defun emacsvox-terminal--reply-fingerprint (rows start end)
  "Identify the completed ROWS from START up to END without keeping their text."
  (secure-hash 'sha256 (string-join (emacsvox-terminal--list-slice rows start end) "\n")))

(defun emacsvox-terminal--launch-after-output (launch screen)
  "Keep the shell in LAUNCH if a control opens after output on SCREEN.
Mark the completed rows to avoid repeating them when the control closes."
  (if-let* ((parent (plist-get launch :parent))
            (row (plist-get parent :row))
            (end (plist-get screen :cursor-row))
            ((< (1+ row) end))
            (rows (plist-get screen :rows))
            (line (nth row rows))
            ((equal (secure-hash 'sha256 line) (plist-get parent :fingerprint)))
            (mark (cons end (emacsvox-terminal--reply-fingerprint rows (1+ row) end))))
      (plist-put (copy-sequence launch) :parent
                 (plist-put (copy-sequence parent) :reported mark))
    launch))

(defun emacsvox-terminal--control-reply (activity screen operation)
  "Find output from ACTIVITY before the returning prompt in SCREEN.
When the calling row no longer matches after an accept OPERATION,
offer the line above the prompt to the reader for confirmation."
  ;; A masked field can print its answer in clear text on exit.
  (unless (or (plist-get screen :shell-start) (plist-get activity :private-output))
    (let* ((parent (plist-get activity :parent))
           (row (plist-get parent :row))
           (end (plist-get screen :cursor-row))
           (rows (plist-get screen :rows)))
      (cond
       ((equal (secure-hash 'sha256 (nth row rows)) (plist-get parent :fingerprint))
        (let ((start (1+ row)) (mark (plist-get parent :reported)))
          (when (and mark (<= (car mark) end)
                     (equal (cdr mark) (emacsvox-terminal--reply-fingerprint rows start (car mark))))
            (setq start (car mark)))
          (list :rows (emacsvox-terminal--list-slice rows start end))))
       ((eq operation 'accept)
        (when-let* ((answer (and (> end 0) (nth (1- end) rows))))
          (list :candidate (string-trim-right (emacsvox-terminal--application-tail answer)))))))))

(defun emacsvox-terminal--control-return (action screen now &optional rule)
  "Confirm ACTION's return to its caller on SCREEN at NOW.
RULE can restrict a reader to `prompt-only' or report that it has
confirmed an unusual prompt position with `position-confirmed'.
A candidate still needs the reader to verify the accepted choice."
  (when-let* ((op (plist-get action :operation))
              ((memq op '(accept cancel)))
              ((< now (plist-get action :deadline)))
              (before (plist-get action :before))
              (area (emacsvox-terminal--application-area screen))
              ((emacsvox-terminal--same-window-p (plist-get before :area) area)))
    (if-let* ((parent (plist-get before :parent)))
        (when-let* ((prompt (emacsvox-terminal--alternate-prompt (emacsvox-terminal--uncovered-view screen)))
                    ((equal prompt (plist-get parent :prompt)))
                    (end (plist-get screen :cursor-row)))
          (let ((row (plist-get parent :row)))
            (cond
             ;; After a resize only the exact prompt on the main screen survives.
             ((not row) (unless (plist-get screen :alternate-screen) (list :prompt prompt)))
             ((eq rule 'prompt-only) (list :prompt prompt))
             ((or (< row end) (eq rule 'position-confirmed))
              (append (list :prompt prompt) (emacsvox-terminal--control-reply before screen op))))))
      ;; After re-entry we can recover a prompt in the same pane, never output.
      (when-let* (((eq op 'cancel)) ((not (plist-get before :incomplete)))
                  (footer (plist-get before :exit-row))
                  ((equal area (plist-get before :area)))
                  ((emacsvox-terminal--alternate-feedback-p 'automatic area))
                  (prompt (emacsvox-terminal--restored-shell-prompt
                           screen area footer (plist-get before :exit-command))))
        (list :prompt prompt)))))

(provide 'emacsvox-terminal-lifecycle)
;;; emacsvox-terminal-lifecycle.el ends here
