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
;; Include a pending burst in the unread count if selection returns
;; before the timer fires.  Report only a cue request or a count.

;;; Code:

(require 'emacsvox-terminal-clock)
(require 'emacsvox-terminal-comparison)
(defvar emacsvox-eat-monitor-background-output)

(defconst emacsvox-terminal--background-cue-minimum-interval 5.0
  "Minimum seconds between cues for one monitored background terminal.")

(defvar-local emacsvox-terminal--unread-output-count 0
  "Number of settled background bursts awaiting acknowledgement.")

(defvar-local emacsvox-terminal--last-background-cue-at nil
  "Time of the last cue request for this terminal.")

(defvar-local emacsvox-terminal--background-output-started-at nil
  "Time at which the pending monitored background-output burst began.")

(defvar-local emacsvox-terminal--background-output-pending-p nil
  "Non-nil when a monitored background text change awaits quiescence.")

(defun emacsvox-terminal--cancel-background-output-burst ()
  "Cancel the pending monitored background-output burst."
  (emacsvox-terminal--disarm 'emacsvox-terminal--background-output-timer)
  (setq emacsvox-terminal--background-output-started-at nil
        emacsvox-terminal--background-output-pending-p nil))

(defun emacsvox-terminal--acknowledge-background-output ()
  "Release the unread count and the previous background cue."
  (setq emacsvox-terminal--unread-output-count 0
        emacsvox-terminal--last-background-cue-at nil))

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

(defun emacsvox-terminal--schedule-background-output-burst (notify)
  "Group changes until the first burst deadline and report through NOTIFY."
  (let* ((now (float-time))
         (start (or emacsvox-terminal--background-output-started-at now))
         (delay (min emacsvox-terminal--quiescence-delay
                     (emacsvox-terminal--burst-remaining now start))))
    (setq emacsvox-terminal--background-output-started-at start
          emacsvox-terminal--background-output-pending-p t)
    ;; Clock checks the buffer, generation and exact timer before calling
    ;; either function.  A lost speech destination can still accrue a count.
    (emacsvox-terminal--arm
     'emacsvox-terminal--background-output-timer delay
     #'emacsvox-terminal--commit-background-output-burst
     #'emacsvox-terminal--finish-background-output-burst notify)))

(defun emacsvox-terminal--monitor-background-output (change notify &optional old new)
  "Monitor a request for attention or a text CHANGE from OLD to NEW.
NOTIFY receives only the symbol `cue' or a positive unread count."
  (when (and emacsvox-eat-monitor-background-output
             (or (eq change 'attention)
                 (and (eq change 'text)
                      (emacsvox-terminal--background-output-change-p old new))))
    (emacsvox-terminal--schedule-background-output-burst notify)))

(defun emacsvox-terminal--commit-background-output-burst ()
  "Commit one pending background-output burst to the unread count."
  (when emacsvox-terminal--background-output-pending-p
    (emacsvox-terminal--cancel-background-output-burst)
    (setq emacsvox-terminal--unread-output-count
          (min most-positive-fixnum (1+ emacsvox-terminal--unread-output-count)))
    t))

(defun emacsvox-terminal--report-background-output (notify)
  "Include any pending burst and call NOTIFY once on a safe return."
  (when emacsvox-eat-monitor-background-output
    (emacsvox-terminal--commit-background-output-burst)
    (when (and (not emacsvox-terminal--secure-input-active-p)
               (emacsvox-terminal--selected-buffer-p)
               (> emacsvox-terminal--unread-output-count 0))
      (funcall notify emacsvox-terminal--unread-output-count)
      (emacsvox-terminal--acknowledge-background-output))))

(defun emacsvox-terminal--finish-background-output-burst (notify)
  "Count a settled burst and ask NOTIFY for a cue or the return report."
  (when (and emacsvox-eat-monitor-background-output
             emacsvox-terminal--background-output-pending-p)
    (if (emacsvox-terminal--selected-buffer-p)
        (emacsvox-terminal--report-background-output notify)
      (emacsvox-terminal--commit-background-output-burst)
      (let ((now (float-time)))
        (when (and (not (active-minibuffer-window))
                   (or (null emacsvox-terminal--last-background-cue-at)
                       (>= (- now emacsvox-terminal--last-background-cue-at)
                           emacsvox-terminal--background-cue-minimum-interval)))
          (setq emacsvox-terminal--last-background-cue-at now)
          (funcall notify 'cue))))))

(provide 'emacsvox-terminal-background)
;;; emacsvox-terminal-background.el ends here
