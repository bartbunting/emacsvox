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

(defvar-local emacsvox-eat--interaction-interrupted nil
  "Withhold delayed application feedback until the next terminal input.")

(defvar-local emacsvox-eat--activity-action nil
  "Action awaiting a change in the current application.")

(defun emacsvox-eat--cancel-activity-action ()
  "Forget this application's pending action without changing its display."
  (emacsvox-eat--disarm 'emacsvox-eat--activity-timer)
  (setq emacsvox-eat--activity-action nil))

(defun emacsvox-eat--interrupt-activity-action (&optional force)
  "Prevent an interrupted redraw from starting a new announcement.
A resize or window change can erase all evidence of the previous
application before its answer arrives.  FORCE also interrupts a launch
whose first action is still unknown.  Resume with the next key."
  (when (or force emacsvox-eat--activity-action)
    (setq emacsvox-eat--interaction-interrupted t)
    (emacsvox-eat--cancel-activity-action)))

(defun emacsvox-eat--begin-interaction ()
  "Start with fresh input or a new process, respecting a local pause."
  (setq emacsvox-eat--interaction-interrupted emacsvox-eat--interpretation-paused)
  (emacsvox-eat--cancel-tracked-action))

(defun emacsvox-eat--expire-activity-action (buffer generation action expired)
  "Release ACTION in BUFFER for GENERATION and notify EXPIRED once."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (= generation emacsvox-eat--generation) (eq action emacsvox-eat--activity-action))
        (emacsvox-eat--cancel-activity-action)
        (funcall expired action)))))

(defun emacsvox-eat--schedule-activity (plan delay expired)
  "Start PLAN for DELAY seconds and call EXPIRED on timeout.
A nil DELAY follows a command reply until completion or interruption.
Each action owns its fields. The reader can reuse PLAN for the next key."
  (let ((action (copy-sequence plan)))
    (setf (plist-get action :deadline) (and delay (+ (float-time) delay)))
    (emacsvox-eat--cancel-activity-action)
    (setq emacsvox-eat--activity-action action)
    (when delay
      (emacsvox-eat--arm 'emacsvox-eat--activity-timer delay #'emacsvox-eat--cancel-activity-action
                         #'emacsvox-eat--expire-activity-action
                         (current-buffer) emacsvox-eat--generation action expired))
    action))

(defvar emacsvox-eat--preparing-input nil
  "Non-nil while the input adapter prepares a key or line for delivery.")

(defvar emacsvox-eat--prepared-input nil
  "Provisional application or shell operation for the current send.")

(defun emacsvox-eat--stage-input (function arguments &optional still-current)
  "Run FUNCTION with ARGUMENTS once delivery is confirmed.
After a redraw, require STILL-CURRENT to confirm continuous focus.
When processing a delivered event directly there is no send to await."
  (if emacsvox-eat--preparing-input
      (setq emacsvox-eat--prepared-input
            (list (current-buffer) emacsvox-eat--generation emacsvox-eat--update-serial
                  function arguments still-current))
    (apply function arguments)))

(defun emacsvox-eat--when-delivered (function &rest arguments)
  "Run FUNCTION with ARGUMENTS on delivery to the unchanged display."
  (emacsvox-eat--stage-input function arguments))

(defun emacsvox-eat--commit-input ()
  "Apply a successful send only to its original terminal and target."
  (when-let* ((pending emacsvox-eat--prepared-input))
    (setq emacsvox-eat--prepared-input nil)
    (pcase-let ((`(,buffer ,generation ,serial ,function ,arguments ,still-current) pending))
      (when (and (eq buffer (current-buffer))
                 (= generation emacsvox-eat--generation)
                 (or (= serial emacsvox-eat--update-serial)
                     (and still-current (funcall still-current))))
        (apply function arguments)))))

(defun emacsvox-eat--record-action-evidence (action evidence)
  "Accumulate EVIDENCE only for the current ACTION without resetting its timer."
  (when (and action (eq action emacsvox-eat--activity-action))
    (while evidence
      (let ((key (pop evidence)) (value (pop evidence)))
        ;; The timer holds the original list. Adding a key with plist-put
        ;; can produce a new head and leave the timer with the old values.
        (unless (eq key :deadline)
          (if-let* ((field (plist-member action key)))
              (setcar (cdr field) value)
            (nconc action (list key value))))))
    t))

(defun emacsvox-eat--tracked-action ()
  "Return the action accumulating evidence across redraws, if any."
  (and (plist-get emacsvox-eat--activity-action :track) emacsvox-eat--activity-action))

(defun emacsvox-eat--cancel-tracked-action ()
  "Stop tracking a redraw when a prompt or new input takes over."
  (when (emacsvox-eat--tracked-action) (emacsvox-eat--cancel-activity-action)))

(provide 'emacsvox-terminal-action)
;;; emacsvox-terminal-action.el ends here
