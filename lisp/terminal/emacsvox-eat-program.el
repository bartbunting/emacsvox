;;; emacsvox-eat-program.el --- Interpret reported terminal program status  -*- lexical-binding: t; -*-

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
;;
;; A program can report its state without changing any terminal cells.
;; Keep one bounded report for inspection.  Only a state, a reason and
;; a percentage can contribute to automatic feedback.  Terminal adapters
;; identify the relevant task and translate their own protocol events.

;;; Code:

(require 'emacsvox-eat-clock)
(require 'emacsvox-eat-output)

(defconst emacsvox-terminal--progress-step 10
  "Percentage points between spoken progress updates.")

(defvar-local emacsvox-terminal--program nil
  "Current task report, independent of the rendered screen.")

(defvar-local emacsvox-terminal--program-announced nil
  "Last percentage presented for this task, or t for a change of state.")

(defun emacsvox-terminal--cancel-program ()
  "Withdraw the pending announcement without losing review information."
  (emacsvox-eat--disarm 'emacsvox-terminal--program-timer))

(defun emacsvox-terminal--clear-program ()
  "End this task without inferring success from a cleared indicator."
  (emacsvox-terminal--cancel-program)
  (setq emacsvox-terminal--program nil
        emacsvox-terminal--program-announced nil))

(defun emacsvox-terminal--program-field (value)
  "Bound untrusted VALUE before copying it for explicit review."
  (when (stringp value)
    (let ((text (string-trim
                 (emacsvox-eat--sanitize-output-row
                  (substring-no-properties
                   value 0 (min (length value) (1+ emacsvox-eat--maximum-review-characters)))))))
      (unless (string-empty-p text) text))))

(defun emacsvox-terminal--program-label ()
  "Describe the current report without using application-supplied text."
  (let ((progress (plist-get emacsvox-terminal--program :progress)))
    (pcase (plist-get emacsvox-terminal--program :state)
      ('working (if progress (format "%d percent" progress) "Working"))
      ('blocked
       (pcase (plist-get emacsvox-terminal--program :kind)
         ('permission "Permission requested")
         ('question "Waiting for an answer")
         ('auth "Authentication required")
         ('paused "Progress paused")
         (_ "Waiting for input")))
      ('done "Task completed")
      ('error "Task failed"))))

(defun emacsvox-terminal--program-review ()
  "Include the program's own description only when asked for its status."
  (when-let* ((report emacsvox-terminal--program)
              (label (emacsvox-terminal--program-label)))
    (string-join
     (delete-dups
      (delq nil (list (plist-get report :app) (plist-get report :title) label
                      (and (eq (plist-get report :state) 'blocked) (plist-get report :progress)
                           (format "%d percent" (plist-get report :progress)))
                      (plist-get report :msg))))
     ". ")))

(defun emacsvox-terminal--record-program (id report)
  "Record the current task ID and REPORT, returning the kind of change.
The report has a :state, an optional wait :kind and :progress percentage.
Changes to the review details alone never request another announcement."
  (let* ((old emacsvox-terminal--program)
         (state (plist-get report :state))
         (kind (and (eq state 'blocked) (plist-get report :kind)))
         (progress (plist-get report :progress))
         (same (and (equal id (plist-get old :id))
                    (eq state (plist-get old :state))
                    (eq kind (plist-get old :kind))))
         (percent (and (natnump progress) (<= progress 100) progress)))
    ;; A new stage can restart its count without changing the task ID.
    ;; Allow estimates to fluctuate by a few points without repeating them.
    (when (or (not same)
              (and (eq state 'working) percent (numberp emacsvox-terminal--program-announced)
                   (>= (- emacsvox-terminal--program-announced percent)
                       emacsvox-terminal--progress-step)))
      (emacsvox-terminal--clear-program))
    (when (memq state '(working blocked done error))
      (setq emacsvox-terminal--program
            (list :id id :state state :kind kind :progress percent
                  :app (emacsvox-terminal--program-field (plist-get report :app))
                  :title (emacsvox-terminal--program-field (plist-get report :title))
                  :msg (emacsvox-terminal--program-field (plist-get report :msg))))
      (if (eq state 'working)
          (unless (and same (eql percent (plist-get old :progress))) 'progress)
        (unless same 'attention)))))

(defun emacsvox-terminal--program-result-p (status)
  "Whether shell STATUS confirms the program's explicit result."
  (pcase (plist-get emacsvox-terminal--program :state)
    ('error (eq status 'failure))
    ('done (eq status 'success))))

(defun emacsvox-terminal--progress-due-p ()
  "Whether the current reading has advanced enough to be worth hearing."
  (when-let* ((percent (plist-get emacsvox-terminal--program :progress)))
    (let ((last (or emacsvox-terminal--program-announced 0)))
      (or (>= (- percent last) emacsvox-terminal--progress-step)
          (and (= percent 100) (< last 100))))))

(defun emacsvox-terminal--program-presented ()
  "Remember the state or milestone just selected for speech."
  (setq emacsvox-terminal--program-announced
        (if (eq (plist-get emacsvox-terminal--program :state) 'working)
            (plist-get emacsvox-terminal--program :progress) t)))

(defun emacsvox-terminal--reported-percentage-p (text)
  "Whether TEXT only repeats the percentage this program reports.
A line containing a question, a name or other information stays audible."
  (when-let* ((percent (plist-get emacsvox-terminal--program :progress))
              ((emacsvox-eat--percentage-status-p text)))
    (save-match-data
      (and (string-match (rx (+ digit) (? "." (+ digit)) "%") text)
           (= percent (string-to-number (match-string 0 text)))))))

(provide 'emacsvox-eat-program)
;;; emacsvox-eat-program.el ends here
