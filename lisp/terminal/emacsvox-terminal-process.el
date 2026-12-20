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
  (unless (local-variable-p 'emacsvox-eat--generation)
    (setq-local emacsvox-eat--generation 0
                emacsvox-eat--active-process
                (get-buffer-process (current-buffer)))))

(defun emacsvox-eat--clear-sensitive-screen-state (&optional protected reset)
  "Forget display content, remaining in PROTECTED input when requested.
A process RESET also releases content-free records such as bell timing."
  (emacsvox-eat--discard-automatic-feedback)
  (emacsvox-terminal--clear-program)
  (emacsvox-eat--release-origin)
  (emacsvox-eat--clear-prompt-state)
  (emacsvox-eat--forget-input-echo)
  (emacsvox-eat--profile-call :reset)
  (emacsvox-eat--kill-review-buffer)
  (emacsvox-eat--clear-background-monitor-state)
  (emacsvox-eat--cancel-quiescence)
  (emacsvox-eat--cancel-completion 'reset)
  (emacsvox-eat--cancel-deletion)
  (emacsvox-eat--cancel-activity-action)
  (emacsvox-eat--publish-views nil nil)
  (emacsvox-eat--reset-display-scope protected)
  (emacsvox-eat--forget-interaction reset)
  (emacsvox-eat--reset-editing (if reset 'process 'row))
  (emacsvox-eat--reset-feedback (if reset 'process 'protected)))

(defun emacsvox-eat--clear-transient-state ()
  "Clear asynchronous terminal interaction state in the current buffer."
  (emacsvox-eat--clear-sensitive-screen-state nil 'reset)
  (emacsvox-terminal--reset-overrides)
  (emacsvox-eat--begin-interaction))

(defun emacsvox-eat--advance-generation ()
  "Invalidate asynchronous state without losing the running process."
  (emacsvox-eat--clear-transient-state)
  (setq emacsvox-eat--generation (1+ emacsvox-eat--generation))
  emacsvox-eat--generation)

(defun emacsvox-terminal--cancel-process ()
  "Detach the process and cancel its callbacks without announcing an exit."
  (setq emacsvox-eat--active-process nil
        emacsvox-terminal--pending-start nil
        emacsvox-terminal--process-subject nil)
  (emacsvox-eat--advance-generation))

(defun emacsvox-terminal--confirm-process (process)
  "Accept PROCESS once, when a spawn has succeeded."
  (when (and emacsvox-terminal--pending-start process)
    (let ((start emacsvox-terminal--pending-start))
      (setq emacsvox-eat--active-process process emacsvox-terminal--pending-start nil)
      (when (and (not (eq start 'quiet)) emacsvox-eat-autospeak
                 (emacsvox-eat--foreground-p))
        (emacsvox-eat--submit
         (if (eq start 'restart) "Terminal process restarted"
           (concat emacsvox-terminal--process-subject " started"))
         (emacsvox-eat--facts 'command-interaction 'operation-started)
         'state-change 'open-object)))))

(defun emacsvox-terminal--begin-process (process baseline &optional quiet subject)
  "Begin a session, then call BASELINE to seed the first display.
PROCESS is a process, :pending before spawn or nil for a process-free
display.  A pre-spawn adapter calls `emacsvox-terminal--confirm-process' on
the first evidence of the child.  QUIET suppresses start feedback.
SUBJECT identifies a command with its own opening announcement."
  (let ((restart (> emacsvox-eat--generation 0)))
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
  (when (and process (eq process emacsvox-eat--active-process))
    (let ((subject emacsvox-terminal--process-subject)
          (generation emacsvox-eat--generation))
      ;; Detach before submitting speech.  A duplicate exit cannot drain
      ;; twice and a new session opened during delivery keeps its timers.
      (setq emacsvox-eat--active-process nil)
      (unwind-protect
          (emacsvox-eat--flush-quiescence-before-exit)
        (when (= generation emacsvox-eat--generation)
          (emacsvox-terminal--cancel-process)
          (when (and emacsvox-eat-autospeak (emacsvox-eat--foreground-p))
            (let ((outcome (or result (emacsvox-terminal--process-result process))))
              (emacsvox-terminal--present-process-exit
               (or subject "Terminal process") (car outcome) (cdr outcome)))))))))

(provide 'emacsvox-terminal-process)
;;; emacsvox-terminal-process.el ends here
