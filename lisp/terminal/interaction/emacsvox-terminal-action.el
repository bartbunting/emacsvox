;;; emacsvox-terminal-action.el --- Pending terminal actions  -*- lexical-binding: t; -*-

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

;; Keep one deadline per application action.  A callback has to match
;; both the terminal generation and the current action in its buffer.

;;; Code:

(require 'emacsvox-terminal-clock)

(defvar-local emacsvox-terminal--interaction-interrupted nil
  "Withhold delayed application feedback until the next terminal input.")

(defvar-local emacsvox-terminal--activity-action nil
  "Action awaiting a change in the current application.")

(defun emacsvox-terminal--cancel-activity-action ()
  "Forget this application's pending action without changing its display."
  (emacsvox-terminal--disarm 'emacsvox-terminal--activity-timer)
  (setq emacsvox-terminal--activity-action nil))

(defun emacsvox-terminal--interrupt-activity-action (&optional force)
  "Prevent an interrupted redraw from starting a new announcement.
A resize or window change can erase all evidence of the previous
application before its answer arrives.  FORCE also interrupts a launch
whose first action is still unknown.  Resume with the next key."
  (when (or force emacsvox-terminal--activity-action)
    (setq emacsvox-terminal--interaction-interrupted t)
    (emacsvox-terminal--cancel-activity-action)))

(defun emacsvox-terminal--begin-interaction ()
  "Start with fresh input or a new process, respecting a local pause."
  (setq emacsvox-terminal--interaction-interrupted emacsvox-terminal--interpretation-paused)
  (emacsvox-terminal--cancel-tracked-action))

(defun emacsvox-terminal--expire-activity-action (buffer generation action expired)
  "Release ACTION in BUFFER for GENERATION and notify EXPIRED once."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (= generation emacsvox-terminal--generation) (eq action emacsvox-terminal--activity-action))
        (emacsvox-terminal--cancel-activity-action)
        (funcall expired action)))))

(defun emacsvox-terminal--schedule-activity (plan delay expired)
  "Start PLAN for DELAY seconds and call EXPIRED on timeout.
A nil DELAY follows a command reply until completion or interruption.
Each action owns its fields. The reader can reuse PLAN for the next key."
  (let ((action (copy-sequence plan)))
    (setf (plist-get action :deadline) (and delay (+ (float-time) delay)))
    (emacsvox-terminal--cancel-activity-action)
    (setq emacsvox-terminal--activity-action action)
    (when delay
      (emacsvox-terminal--arm 'emacsvox-terminal--activity-timer delay #'emacsvox-terminal--cancel-activity-action
                              #'emacsvox-terminal--expire-activity-action
                              (current-buffer) emacsvox-terminal--generation action expired))
    action))

(defvar emacsvox-terminal--preparing-input nil
  "Non-nil while the input adapter prepares a key or line for delivery.")

(defvar emacsvox-terminal--prepared-input nil
  "Provisional application or shell operation for the current send.")

(defun emacsvox-terminal--stage-input (function arguments &optional still-current)
  "Run FUNCTION with ARGUMENTS once delivery is confirmed.
After a redraw, require STILL-CURRENT to confirm continuous focus.
When processing a delivered event directly there is no send to await."
  (if emacsvox-terminal--preparing-input
      (setq emacsvox-terminal--prepared-input
            (list (current-buffer) emacsvox-terminal--generation emacsvox-terminal--update-serial
                  function arguments still-current))
    (apply function arguments)))

(defun emacsvox-terminal--when-delivered (function &rest arguments)
  "Run FUNCTION with ARGUMENTS on delivery to the unchanged display."
  (emacsvox-terminal--stage-input function arguments))

(defun emacsvox-terminal--commit-input ()
  "Apply a successful send only to its original terminal and target."
  (when-let* ((pending emacsvox-terminal--prepared-input))
    (setq emacsvox-terminal--prepared-input nil)
    (pcase-let ((`(,buffer ,generation ,serial ,function ,arguments ,still-current) pending))
      (when (and (eq buffer (current-buffer))
                 (= generation emacsvox-terminal--generation)
                 (or (= serial emacsvox-terminal--update-serial)
                     (and still-current (funcall still-current))))
        (apply function arguments)))))

(defun emacsvox-terminal--record-action-evidence (action evidence)
  "Accumulate EVIDENCE only for the current ACTION without resetting its timer."
  (when (and action (eq action emacsvox-terminal--activity-action))
    (while evidence
      (let ((key (pop evidence)) (value (pop evidence)))
        ;; The timer holds the original list. Adding a key with plist-put
        ;; can produce a new head and leave the timer with the old values.
        (unless (eq key :deadline)
          (if-let* ((field (plist-member action key)))
              (setcar (cdr field) value)
            (nconc action (list key value))))))
    t))

(defun emacsvox-terminal--tracked-action ()
  "Return the action accumulating evidence across redraws, if any."
  (and (plist-get emacsvox-terminal--activity-action :track) emacsvox-terminal--activity-action))

(defun emacsvox-terminal--cancel-tracked-action ()
  "Stop tracking a redraw when a prompt or new input takes over."
  (when (emacsvox-terminal--tracked-action) (emacsvox-terminal--cancel-activity-action)))

(provide 'emacsvox-terminal-action)
;;; emacsvox-terminal-action.el ends here
