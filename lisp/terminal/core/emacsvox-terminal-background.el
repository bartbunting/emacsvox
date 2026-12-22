;;; emacsvox-terminal-background.el --- Count unread terminal output  -*- lexical-binding: t; -*-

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

;; Text changes and requests for attention share one timer per terminal.
;; Keep only the start time and identity of the pending burst.  Include
;; it in the unread count if selection returns before the timer fires.

;;; Code:

(require 'emacsvox-terminal-presentation)
(eval-when-compile (require 'cl-lib))
(defvar emacsvox-eat-monitor-background-output)

(defvar-local emacsvox-terminal--background-output-started-at nil
  "Time at which the pending monitored background-output burst began.")

(defvar-local emacsvox-terminal--background-output-serial 0
  "Monotonic serial number for monitored background-output updates.")

(defvar-local emacsvox-terminal--background-output-pending-p nil
  "Non-nil when a monitored background text change awaits quiescence.")

(defun emacsvox-terminal--cancel-background-output-burst ()
  "Cancel the pending monitored background-output burst."
  (emacsvox-terminal--disarm 'emacsvox-terminal--background-output-timer)
  (setq emacsvox-terminal--background-output-started-at nil
        emacsvox-terminal--background-output-pending-p nil))

(defun emacsvox-terminal--clear-background-monitor-state ()
  "Forget pending and unread monitored background-output state."
  (emacsvox-terminal--cancel-background-output-burst)
  (emacsvox-terminal--acknowledge-background-output))

(defun emacsvox-terminal--background-output-change-p (old new)
  "Return non-nil when OLD to NEW is monitorable terminal text output."
  (when (and old new)
    (let ((diff (emacsvox-terminal--screen-diff old new)))
      (and (plist-get diff :comparable)
           (plist-get diff :text-changed)
           (not (plist-get diff :size-changed))))))

(defun emacsvox-terminal--schedule-background-output-burst ()
  "Coalesce a monitored text change or a program requesting attention."
  (let* ((now (float-time))
         (start (or emacsvox-terminal--background-output-started-at now))
         (delay (min emacsvox-terminal--quiescence-delay
                     (emacsvox-terminal--burst-remaining now start))))
    (setq emacsvox-terminal--background-output-started-at start
          emacsvox-terminal--background-output-pending-p t)
    (cl-incf emacsvox-terminal--background-output-serial)
    (emacsvox-terminal--arm
     'emacsvox-terminal--background-output-timer delay
     #'emacsvox-terminal--commit-background-output-burst
     #'emacsvox-terminal--finish-background-output-burst
     (current-buffer) emacsvox-terminal--generation emacsvox-terminal--background-output-serial)))

(defun emacsvox-terminal--monitor-background-output (change &optional old new)
  "Monitor a request for attention or a text CHANGE from OLD to NEW."
  (when (and emacsvox-eat-monitor-background-output
             (or (eq change 'attention)
                 (and (eq change 'text)
                      (emacsvox-terminal--background-output-change-p old new))))
    (emacsvox-terminal--schedule-background-output-burst)))

(defun emacsvox-terminal--commit-background-output-burst ()
  "Commit one pending background-output burst to the unread count."
  (when emacsvox-terminal--background-output-pending-p
    (emacsvox-terminal--cancel-background-output-burst)
    (emacsvox-terminal--count-background-burst)
    t))

(defun emacsvox-terminal--finish-background-output-burst
    (buffer generation serial)
  "Finish BUFFER's monitored background burst GENERATION and SERIAL."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and emacsvox-eat-monitor-background-output
                 emacsvox-terminal--background-output-timer
                 emacsvox-terminal--background-output-pending-p
                 (= generation emacsvox-terminal--generation)
                 (= serial emacsvox-terminal--background-output-serial))
        (emacsvox-terminal--commit-background-output-burst)
        (if (emacsvox-terminal--selected-buffer-p)
            (emacsvox-terminal--present-unread-output-count)
          (emacsvox-terminal--cue-background-output))))))

(defun emacsvox-terminal--report-background-output ()
  "Include the last pending burst when returning to this terminal."
  (when emacsvox-eat-monitor-background-output
    (emacsvox-terminal--commit-background-output-burst)
    (emacsvox-terminal--present-unread-output-count)))

(provide 'emacsvox-terminal-background)
;;; emacsvox-terminal-background.el ends here
