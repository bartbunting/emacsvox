;;; emacsvox-eat-lifecycle.el --- Follow applications across EAT redraws  -*- lexical-binding: t; -*-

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

(require 'emacsvox-eat-layout)

(defun emacsvox-eat--caller-matches-p (caller activity)
  "Whether CALLER can resume after ACTIVITY in the same area.
A missing window identity cannot stand in for a numbered window."
  (let ((source (plist-get caller :area))
        (target (plist-get activity :area)))
    (and source target
         (equal (plist-get source :window) (plist-get target :window))
         (emacsvox-eat--same-area-p source target))))

(defun emacsvox-eat--with-caller (activity caller)
  "Attach CALLER to a confirmed ACTIVITY in the same area.
Keep the input context alone, without the submission or old display."
  (when (emacsvox-eat--caller-matches-p caller activity)
    (plist-put (copy-sequence activity) :return-to caller)))

(defun emacsvox-eat--child-result (action result)
  "Keep the caller when ACTION confirms a child display in RESULT.
A submission starts in an input field. A launch already knows its
shell. Further navigation can inherit the original caller."
  (if-let* ((activity (plist-get result :activity))
            (caller (pcase (plist-get action :operation)
                      ('submit (plist-get action :before))
                      ('open (plist-get action :return-to))
                      (_ (let ((origin (plist-get action :origin)))
                           (plist-get (plist-get origin :activity) :return-to)))))
            (child (emacsvox-eat--with-caller activity caller)))
      (plist-put (copy-sequence result) :activity child)
    result))

(defun emacsvox-eat--continue-child (old new activity)
  "Carry a confirmed caller across a redraw of ACTIVITY from OLD to NEW."
  (let ((prior (plist-get old :activity)))
    (or (and (eq (plist-get prior :kind) (plist-get activity :kind))
             (equal (plist-get old :size) (plist-get new :size))
             (equal (plist-get old :generation) (plist-get new :generation))
             (emacsvox-eat--with-caller activity (plist-get prior :return-to)))
        activity)))

(defun emacsvox-eat--return-plan (screen)
  "Request confirmation of the caller when leaving the activity on SCREEN."
  (when-let* ((activity (plist-get screen :activity))
              (caller (plist-get activity :return-to))
              ((emacsvox-eat--caller-matches-p caller activity)))
    (list :before caller :origin screen :operation 'return :track t :timeout 'completion)))

(defun emacsvox-eat--selection-token (current previous area now)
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

(defun emacsvox-eat--stable-selection-since (action activity)
  "Return the start of a stable selection in ACTIVITY after ACTION.
Changing measurements can update the result without postponing it.
Keep the normal redraw delay while still on the starting item."
  (when-let* ((token (plist-get activity :selection-token)))
    (when (pcase (plist-get action :operation)
            ('open t)
            ('move (not (equal (car token) (plist-get (plist-get action :before) :selection-id)))))
      (cdr token))))

(defun emacsvox-eat--resizing-control (old new area prior now timeout)
  "Remember PRIOR from NOW for TIMEOUT seconds during a resize of AREA.
EAT can truncate a footer or caption in OLD before NEW is complete.
A direct control can recover its shell prompt. A numbered window
can only confirm that the same selection was already announced.
The next key clears any unused hint."
  (when (and (plist-get old :alternate-screen) (plist-get new :alternate-screen)
             (equal (plist-get old :generation) (plist-get new :generation))
             (not (or (plist-get area :layout) (plist-get old :layout)
                      (plist-get new :mux-control) (plist-get new :activity)
                      (plist-get new :reader-hint) (plist-get new :reader-field))))
    (let* ((hint (plist-get old :reader-hint))
           (source (plist-get prior :area))
           (window (or (plist-get source :window) (plist-get hint :window)))
           (visible (plist-get area :window)))
      (cond
       ((and visible (not (equal visible window))) nil)
       ((and (not (equal (plist-get old :size) (plist-get new :size)))
             (or (plist-get prior :direct)
                 (and (plist-get prior :selection-id)
                      (emacsvox-eat--alternate-feedback-p 'automatic source))))
        (list :kind (plist-get prior :kind) :control t :direct (plist-get prior :direct)
              :window window :selection-id (plist-get prior :selection-id)
              :parent (when-let* (((plist-get prior :direct))
                                  (prompt (plist-get (plist-get prior :parent) :prompt)))
                        (list :prompt prompt))
              :deadline (+ now timeout)))
       ((and (plist-get hint :control)
             (plist-get hint :deadline) (< now (plist-get hint :deadline))) hint)))))

(defun emacsvox-eat--control-history (old new prior action now timeout)
  "Find which facts from OLD can help recognise a control in NEW.
PRIOR is the last control that owned input. A reader may use it as
:previous only in the same area at the same size. A hint retained
from NOW for TIMEOUT seconds can confirm identity after a resize,
but carries no row positions or pending keys."
  (let* ((area (emacsvox-eat--application-area new))
         (same-process (equal (plist-get old :generation) (plist-get new :generation)))
         (same-size (and same-process (equal (plist-get old :size) (plist-get new :size))))
         (prior (and same-process prior))
         (previous (and prior same-size (emacsvox-eat--same-area-p (plist-get prior :area) area) prior))
         (operation (and same-size (plist-get action :operation))))
    (list :area area :prior prior :previous previous :operation operation
          :interrupt (and action (not same-size))
          :launch (and (eq operation 'launch) (plist-get action :before))
          :direct-entry (and same-process old (not (plist-get old :alternate-screen)))
          :hint (and (not previous) (or prior (plist-get old :reader-hint))
                     (emacsvox-eat--resizing-control old new area prior now timeout)))))

(defun emacsvox-eat--control-transition (history current observed-at)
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
                           (and launch (emacsvox-eat--same-window-p (plist-get launch :area) area) launch)))
               (direct (and (not (or (plist-get area :window) (plist-get area :layout)))
                            (or (plist-get caller :direct)
                                (and continuing (plist-get prior :direct))
                                (plist-get history :direct-entry))))
               (token (and observed-at (emacsvox-eat--selection-token current same area observed-at)))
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

(defun emacsvox-eat--selection-outcome (action activity)
  "Return a pending or quiet outcome for ACTION before asking ACTIVITY.
After a resize the heading may return before the selected row.
Check the complete selection before suppressing a repeated reading."
  (cond
   ((or (plist-get activity :incomplete) (plist-get action :partial))
    '(:outcome waiting))
   ((and (plist-get action :previous-selection)
         (equal (plist-get action :previous-selection) (plist-get activity :selection-id)))
    '(:outcome quiet))))

(provide 'emacsvox-eat-lifecycle)
;;; emacsvox-eat-lifecycle.el ends here
