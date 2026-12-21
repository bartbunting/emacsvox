;;; emacsvox-terminal-process.el --- Own terminal process generations  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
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

;; Follow the process from initial setup to the last rendered row.
;; A new generation invalidates pending actions, views and timer callbacks.

;;; Code:

(require 'emacsvox-terminal-commands)

(defvar-local emacsvox-terminal--process-subject nil
  "Optional description of the command which owns this terminal process.")

(defvar-local emacsvox-terminal--pending-start nil
  "Start feedback to consider once the adapter has a process identity.")

(defun emacsvox-terminal--initialize-process ()
  "Record an existing process once when the adapter attaches."
  (unless (local-variable-p 'emacsvox-terminal--generation)
    (setq-local emacsvox-terminal--generation 0
                emacsvox-terminal--active-process
                (get-buffer-process (current-buffer)))))

(defun emacsvox-terminal--discard-display-feedback (boundary)
  "Forget observations and queued speech that cannot cross BOUNDARY.
A screen of uncertain origin leaves an existing frozen review intact."
  (emacsvox-terminal--discard-automatic-feedback)
  (emacsvox-terminal--clear-prompt-state)
  (emacsvox-terminal--forget-input-echo)
  (emacsvox-terminal--profile-call :reset)
  (emacsvox-terminal--clear-background-monitor-state)
  (emacsvox-terminal--cancel-quiescence)
  (emacsvox-terminal--cancel-completion 'reset)
  (emacsvox-terminal--cancel-deletion)
  (emacsvox-terminal--cancel-activity-action)
  (emacsvox-terminal--forget-interaction (eq boundary 'process))
  (emacsvox-terminal--reset-editing (if (eq boundary 'protected) 'row boundary))
  (emacsvox-terminal--reset-feedback boundary))

(defun emacsvox-terminal--clear-sensitive-screen-state (&optional protected reset)
  "Forget display content, remaining in PROTECTED input when requested.
A process RESET also releases content-free records such as bell timing."
  (emacsvox-terminal--discard-display-feedback (if reset 'process 'protected))
  (emacsvox-terminal--release-origin)
  (emacsvox-terminal--kill-review-buffer)
  (emacsvox-terminal--publish-views nil nil)
  (emacsvox-terminal--reset-display-scope protected))

(defun emacsvox-terminal--clear-transient-state ()
  "Clear asynchronous terminal interaction state in the current buffer."
  (emacsvox-terminal--clear-sensitive-screen-state nil 'reset)
  (emacsvox-terminal--reset-overrides)
  (emacsvox-terminal--begin-interaction))

(defun emacsvox-terminal--advance-generation ()
  "Invalidate asynchronous state without losing the running process."
  (emacsvox-terminal--clear-transient-state)
  (setq emacsvox-terminal--generation (1+ emacsvox-terminal--generation))
  emacsvox-terminal--generation)

(defun emacsvox-terminal--cancel-process ()
  "Detach the process and cancel its callbacks without announcing an exit."
  (setq emacsvox-terminal--active-process nil
        emacsvox-terminal--pending-start nil
        emacsvox-terminal--process-subject nil)
  (emacsvox-terminal--advance-generation))

(defun emacsvox-terminal--confirm-process (process)
  "Accept PROCESS once, when a spawn has succeeded."
  (when (and emacsvox-terminal--pending-start process)
    (let ((start emacsvox-terminal--pending-start))
      (setq emacsvox-terminal--active-process process emacsvox-terminal--pending-start nil)
      (when (and (not (eq start 'quiet)) emacsvox-eat-autospeak
                 (emacsvox-terminal--foreground-p))
        (emacsvox-terminal--submit
         (if (eq start 'restart) "Terminal process restarted"
           (concat emacsvox-terminal--process-subject " started"))
         (emacsvox-terminal--facts 'command-interaction 'operation-started)
         'state-change 'open-object)))))

(defun emacsvox-terminal--begin-process (process baseline &optional quiet subject)
  "Begin a session, then call BASELINE to seed the first display.
PROCESS is a process, :pending before spawn or nil for a process-free
display.  A pre-spawn adapter calls `emacsvox-terminal--confirm-process' on
the first evidence of the child.  QUIET suppresses start feedback.
SUBJECT identifies a command with its own opening announcement."
  (let ((restart (> emacsvox-terminal--generation 0)))
    (emacsvox-terminal--cancel-process)
    (when process
      (setq emacsvox-terminal--process-subject subject
            emacsvox-terminal--pending-start
            (cond (quiet 'quiet) (subject 'start) (restart 'restart) (t 'quiet))))
    (funcall baseline)
    (unless (eq process :pending) (emacsvox-terminal--confirm-process process))))

(defun emacsvox-terminal--finish-process (process &optional result)
  "Drain the final display and close the generation owned by PROCESS.
RESULT supplies (STATUS . CODE) when an event pipe represents the child.
An ordinary Emacs child supplies its own status and signal number."
  (when (and process (eq process emacsvox-terminal--active-process))
    (let ((subject emacsvox-terminal--process-subject)
          (generation emacsvox-terminal--generation))
      ;; Detach before submitting speech.  A duplicate exit cannot drain
      ;; twice and a new session opened during delivery keeps its timers.
      (setq emacsvox-terminal--active-process nil)
      (unwind-protect
          (emacsvox-terminal--flush-quiescence-before-exit)
        (when (= generation emacsvox-terminal--generation)
          (emacsvox-terminal--cancel-process)
          (when (and emacsvox-eat-autospeak (emacsvox-terminal--foreground-p))
            (let ((outcome (or result (emacsvox-terminal--process-result process))))
              (emacsvox-terminal--present-process-exit
               (or subject "Terminal process") (car outcome) (cdr outcome)))))))))

(provide 'emacsvox-terminal-process)
;;; emacsvox-terminal-process.el ends here
