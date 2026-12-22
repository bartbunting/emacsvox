;;; emacsvox-terminal-mux-input.el --- Track delivered tmux and Screen commands  -*- lexical-binding: t; -*-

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

;; Match a prefix and the following key to the windows that received
;; them.  Keep a command until its reply, cancellation or deadline.
;; The multiplexer readers interpret the display and the adapter sends
;; each key.  This library never sends input or speaks the result.

;;; Code:

(require 'emacsvox-terminal-mux)
(require 'emacsvox-terminal-keys)
(require 'emacsvox-terminal-motion)

(defvar-local emacsvox-terminal--mux-prefix nil
  "Generation and path through the window receiving a multiplexer prefix.")

(defvar-local emacsvox-terminal--mux-request nil
  "Most recent delivered action in a recognised multiplexer window.")

(defun emacsvox-terminal--mux-prefix-pending-p ()
  "Whether the next key belongs to a multiplexer prefix."
  (not (null emacsvox-terminal--mux-prefix)))

(defun emacsvox-terminal--take-mux-prefix ()
  "Consume the prefix without disturbing a command already sent."
  (prog1 emacsvox-terminal--mux-prefix
    (setq emacsvox-terminal--mux-prefix nil)))

(defun emacsvox-terminal--restore-mux-prefix (prefix prior new outer)
  "Restore PREFIX if dismissing PRIOR exposed its destination in NEW and OUTER.
Screen can uncover a caption on the prefix itself."
  (when (and prefix (eq (plist-get prior :kind) 'notice)
             (emacsvox-terminal--mux-prefix-current-p
              prefix emacsvox-terminal--generation (emacsvox-terminal--window-locations new outer)))
    (setq emacsvox-terminal--mux-prefix prefix)))

(defun emacsvox-terminal--mux-request-pending-p ()
  "Whether a command still shares the pending burst, even at its deadline."
  (not (null emacsvox-terminal--mux-request)))

(defun emacsvox-terminal--mux-input-wait-until ()
  "Return the time to hold the current redraw for the delivered command."
  (emacsvox-terminal--mux-wait-until
   emacsvox-terminal--mux-request emacsvox-terminal--update-serial
   emacsvox-terminal--screen-snapshot emacsvox-terminal--outer-screen))

(defun emacsvox-terminal--mux-current-request ()
  "Return this terminal's most recent action while it can still explain a redraw."
  (when (and emacsvox-terminal--mux-request
             (<= (float-time) (plist-get emacsvox-terminal--mux-request :deadline)))
    emacsvox-terminal--mux-request))

(defun emacsvox-terminal--take-mux-request (&optional discard-prefix)
  "Consume the current request, dropping its prefix too on DISCARD-PREFIX."
  (prog1 (emacsvox-terminal--mux-current-request)
    (setq emacsvox-terminal--mux-request nil)
    (when discard-prefix (emacsvox-terminal--take-mux-prefix))))

(defun emacsvox-terminal--keep-opening-hint (hint)
  "Keep HINT for a late multiplexer redraw when a destination is known."
  (when hint (setq emacsvox-terminal--mux-request hint)))

(defun emacsvox-terminal--mux-input-ready-p (count)
  "Whether a single delivered multiplexer input of COUNT copies can be followed."
  (and (equal count 1)
       (or emacsvox-terminal--alternate-screen-output emacsvox-terminal--alternate-screen-editing)
       (not (or emacsvox-terminal--interpretation-paused emacsvox-terminal--secure-input-active-p
                emacsvox-terminal--paste-echo (emacsvox-terminal--protected-row-p)))
       (emacsvox-terminal--foreground-p) (emacsvox-terminal--following-live-p)))

(defun emacsvox-terminal--prepare-mux-field (opening event action count)
  "Plan COUNT copies of EVENT and ACTION before the field for OPENING appears.
Keep the delivered command in place while the adapter sends this key.
Its field can arrive before the new key has been confirmed."
  (when-let* ((opening)
              ((emacsvox-terminal--mux-input-ready-p count))
              (plan (emacsvox-terminal--mux-field-input
                     opening event action emacsvox-terminal--screen-snapshot emacsvox-terminal--outer-screen)))
    (emacsvox-terminal--keep-opening-hint opening)
    plan))

(defun emacsvox-terminal--mux-deadline (wait)
  "Allow one final redraw after the optional Screen timer expires at WAIT."
  (max (+ (float-time) emacsvox-terminal--navigation-timeout) (+ (or wait 0) 0.2)))

(defun emacsvox-terminal--mux-control-key (control event action count)
  "Remember EVENT sent to CONTROL for a verified edit or navigation.
ACTION identifies a deletion or submission of COUNT keys.  Never
record a confirmation answer as field input."
  (when (emacsvox-terminal--mux-input-ready-p count)
    (let* ((tool (plist-get control :tool))
           (intent (emacsvox-terminal--mux-control-action control event))
           (wait (plist-get intent :wait-until))
           (label (plist-get intent :label))
           (next (plist-get intent :next))
           (field (and emacsvox-terminal--alternate-screen-editing (plist-get control :field)))
           (operation
            (when field
              (cond
               ((memq event '(left ?\C-b home ?\C-a)) 'left)
               ((memq event '(right ?\C-f end ?\C-e)) 'right)
               ((memq action emacsvox-terminal--deletion-actions) 'edit)
               ((and (not action) (characterp event) (>= event 32)
                     (emacsvox-terminal--record-input event)) 'edit)))))
      (unless (and (eq operation 'edit) (not action)) (emacsvox-terminal--take-input-echo))
      ;; A delivered key can change what the next key means without
      ;; changing a cell.  Preserve the original control for comparison.
      (unless (eq next control)
        (emacsvox-terminal--refine-view :mux-control next))
      (setq emacsvox-terminal--mux-request
            (list :tool tool :key event :control control :label label :operation operation
                  :parents (plist-get control :parents)
                  :edit action :count count :serial emacsvox-terminal--update-serial :partial nil :wait-until wait
                  :deadline (emacsvox-terminal--mux-deadline wait))))))

(defun emacsvox-terminal--notice-motion (event count)
  "Defer a single delivered movement EVENT while a notice holds the cursor.
Ignore repeated input of COUNT copies, text entry and prefix keys."
  (when-let* ((prior (plist-get emacsvox-terminal--screen-snapshot :mux-control))
              ((eq (plist-get prior :kind) 'notice)) ((plist-get prior :return-point))
              ((emacsvox-terminal--mux-input-ready-p count))
              ((or (memq event '(up down left right C-left C-right))
                   (memq event (if-let* ((profile (emacsvox-terminal--profile-reader)))
                                   (plist-get profile :motions)
                                 '(?\C-p ?\C-n))))))
    (setq emacsvox-terminal--mux-request
          (list :motion event :profile emacsvox-eat-application-profile
                :tool (plist-get prior :tool) :parents (plist-get prior :parents)
                :deadline (+ (float-time) emacsvox-terminal--navigation-timeout)))))

(defun emacsvox-terminal--take-notice-motion (prior before new outer)
  "Return (EVENT . VIEW) if NEW and OUTER uncover PRIOR's window in BEFORE.
Leave a pending key alone while its destination is still obscured."
  (when-let* ((request (emacsvox-terminal--mux-current-request))
              (event (plist-get request :motion))
              ((eq (plist-get request :profile) emacsvox-eat-application-profile))
              ((emacsvox-terminal--mux-input-ready-p 1))
              (old (emacsvox-terminal--mux-resume-motion prior before new outer))
              ((or (not (emacsvox-terminal--profile-reader))
                   (and (emacsvox-terminal--profile-call :visible old)
                        (emacsvox-terminal--profile-call :visible new)))))
    (setq emacsvox-terminal--mux-request nil)
    (cons event old)))

(defun emacsvox-terminal--track-mux-command (request now)
  "Assign REQUEST to this update and allow time for a redraw from NOW."
  (let ((wait (plist-get request :wait-until)))
    ;; The first redraw of a new position can arrive after the quiet
    ;; interval. A confirmed move or notice ends the wait early.
    (when (emacsvox-terminal--mux-expects-move-p request)
      (setq wait (max (or wait 0) (+ now emacsvox-terminal--quiescence-maximum-delay))))
    (setq emacsvox-terminal--mux-request
          (append (plist-put request :wait-until wait)
                  (list :serial emacsvox-terminal--update-serial :deadline (emacsvox-terminal--mux-deadline wait))))))

(defun emacsvox-terminal--mux-pane-key (event count)
  "Track a delivered EVENT with COUNT copies without sending a second key."
  (let ((prefix (emacsvox-terminal--take-mux-prefix)))
    (when-let* (((or prefix (emacsvox-terminal--mux-prefix-tool event)))
                ((emacsvox-terminal--mux-input-ready-p count))
                (now (float-time))
                (route (emacsvox-terminal--mux-key
                        event prefix emacsvox-terminal--generation emacsvox-terminal--screen-snapshot
                        emacsvox-terminal--outer-screen now)))
      (setq emacsvox-terminal--mux-prefix (plist-get route :prefix))
      (when-let* ((key (plist-get route :forward)))
        (emacsvox-terminal--mux-control-key (plist-get route :control) key
                                             (car (emacsvox-terminal--key-intent key count)) count))
      (when-let* ((request (plist-get route :request)))
        (emacsvox-terminal--track-mux-command request now))
      t)))

(defun emacsvox-terminal--delivered-control-key (event action count)
  "Follow delivered EVENT and ACTION with COUNT through the visible levels.
Return the path to settle even if this control produces no redraw."
  (unless (emacsvox-terminal--mux-pane-key event count)
    (if-let* ((control (emacsvox-terminal--mux-input-control emacsvox-terminal--screen-snapshot)))
        (emacsvox-terminal--mux-control-key control event action count)
      ;; A confirmed prefix consumes its key without changing the display.
      ;; Only the level that received the key can claim its next redraw.
      (unless (emacsvox-terminal--notice-motion event count)
        (emacsvox-terminal--commit-input))))
  (cond
   ((plist-get emacsvox-terminal--mux-request :await-field) nil)
   ((plist-get emacsvox-terminal--mux-request :origin) (emacsvox-terminal--mux-path emacsvox-terminal--mux-request))
   ((plist-get emacsvox-terminal--mux-request :label)
    (emacsvox-terminal--mux-path (plist-get emacsvox-terminal--mux-request :control)))))

(defun emacsvox-terminal--record-mux-field-echo (action partial)
  "Record PARTIAL and return non-nil if this control still owns ACTION."
  (when (and action (eq action emacsvox-terminal--mux-request))
    (setf (plist-get action :partial) partial)
    t))

(provide 'emacsvox-terminal-mux-input)
;;; emacsvox-terminal-mux-input.el ends here
