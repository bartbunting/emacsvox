;;; emacsvox-terminal-program-timing.el --- Schedule progress and requests for attention  -*- lexical-binding: t; -*-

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

;; Reconcile direct reports with visible meters on their own deadline.
;; Allow the display to complete a question once before announcing a
;; waiting program.  A background request joins the unread count.

;;; Code:

(require 'emacsvox-terminal-background)
(require 'emacsvox-terminal-presentation)
(require 'emacsvox-terminal-question)
(defvar emacsvox-eat-autospeak)

(defun emacsvox-terminal--program-eligible-p (&optional collecting)
  "Check focus, output policy and input protection for a live report.
While COLLECTING, a program may report before the first cursor is
painted.  Require a real live position when the timer fires."
  (and (or (emacsvox-terminal--automatic-eligible-p)
           (and collecting emacsvox-eat-autospeak (emacsvox-terminal--foreground-p)
                (not (emacsvox-terminal--cursor))))
       (not (or emacsvox-terminal--secure-input-active-p (emacsvox-terminal--paste-input-p)))
       (or emacsvox-terminal--alternate-screen-output (not (emacsvox-terminal--alternate-p)))))

(defun emacsvox-terminal--finish-program (&optional waited)
  "Speak the latest eligible report, allowing a pending question to settle.
WAITED means that the pending display already had its full time budget."
  (emacsvox-terminal--cancel-program)
  (when (emacsvox-terminal--program-eligible-p)
    (if (and (not waited) emacsvox-terminal--quiescence-timer
             (memq (plist-get emacsvox-terminal--program :state) '(working blocked))
             (or (plist-get emacsvox-terminal--program :row)
                 (emacsvox-terminal--question-at-cursor emacsvox-terminal--screen-snapshot)))
        (emacsvox-terminal--arm 'emacsvox-terminal--program-timer
                                emacsvox-terminal--quiescence-maximum-delay
                                #'emacsvox-terminal--cancel-program
                                #'emacsvox-terminal--finish-program 'waited)
      (emacsvox-terminal--present-program))))

(defun emacsvox-terminal--program-update (id report &optional quiet)
  "Observe the program's REPORT for task ID.
QUIET updates a restored session without announcing earlier activity."
  (emacsvox-terminal--schedule-program (emacsvox-terminal--record-report id report) quiet))

(defun emacsvox-terminal--settled-meter (reading)
  "Report READING from a display that has already settled."
  (emacsvox-terminal--schedule-program (emacsvox-terminal--record-meter reading) nil 'settled))

(defun emacsvox-terminal--schedule-program (change quiet &optional settled)
  "Schedule CHANGE unless QUIET.  A SETTLED display has already waited."
  (cond
   ((or quiet emacsvox-terminal--interpretation-paused)
    (emacsvox-terminal--cancel-program))
   ((not change) nil)
   ((not (emacsvox-terminal--selected-buffer-p))
    (emacsvox-terminal--cancel-program)
    (emacsvox-terminal--monitor-background-output change #'emacsvox-terminal--present-background-output))
   ((not (emacsvox-terminal--program-eligible-p 'collecting))
    (emacsvox-terminal--cancel-program))
   ((and (eq change 'progress) (not (emacsvox-terminal--progress-due-p)))
    (emacsvox-terminal--cancel-program))
   ;; Don't move the deadline on every tick.  A change of task,
   ;; state or reason has already cancelled the old timer.
   ((not emacsvox-terminal--program-timer)
    (let ((delay (max (if settled 0 emacsvox-terminal--quiescence-delay)
                      (if (eq change 'progress)
                          (emacsvox-terminal--progress-delay (float-time))
                        0))))
      (if (zerop delay)
          (emacsvox-terminal--finish-program)
        (emacsvox-terminal--arm 'emacsvox-terminal--program-timer delay
                                #'emacsvox-terminal--cancel-program
                                #'emacsvox-terminal--finish-program))))))

(provide 'emacsvox-terminal-program-timing)
;;; emacsvox-terminal-program-timing.el ends here
