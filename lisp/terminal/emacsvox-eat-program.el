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
;; Interpret evidence from the running program, the visible command and
;; its shell.  Keep one bounded record for the active display.  A report
;; can arrive on either side of a redraw.  Only the displayed question
;; can supply its wording for automatic speech.

;;; Code:

(require 'emacsvox-eat-clock)
(require 'emacsvox-eat-output)

(defvar emacsvox-eat-progress-feedback)
(defvar emacsvox-eat-progress-interval)

(defconst emacsvox-eat--status-minimum-interval 1.5
  "Minimum seconds between ordinary status or milestone updates.")

(defconst emacsvox-terminal--progress-step 10
  "Percentage points between spoken progress updates.")

(defvar-local emacsvox-terminal--program nil
  "Current task and its evidence from a report, the display or the shell.")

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
  "Describe the current state without quoting a private report message."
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
      ('error "Task failed")
      ('cancelled "Task cancelled"))))

(defun emacsvox-terminal--program-review ()
  "Include the program's own description only when asked for its status."
  (when-let* ((report emacsvox-terminal--program)
              (label (or (plist-get report :text) (emacsvox-terminal--program-label))))
    (string-join
     (delete-dups
      (delq nil (list (plist-get report :app) (plist-get report :title)
                      (unless (and (plist-get report :question)
                                   (eq (plist-get report :kind) 'question))
                        label)
                      (and (eq (plist-get report :state) 'blocked) (plist-get report :progress)
                           (format "%d percent" (plist-get report :progress)))
                      (plist-get report :msg)
                      (plist-get report :question))))
     ". ")))

(defun emacsvox-terminal--record-program (id report &optional source field)
  "Record task ID and REPORT from SOURCE, returning the kind of change.
SOURCE defaults to a program report.  A display can confirm the same
wait with a visible FIELD.  A shell can confirm a result.  A change to review
details alone never requests another announcement."
  (let* ((old emacsvox-terminal--program)
         (source (or source 'report))
         (state (plist-get report :state))
         (kind (and (eq state 'blocked) (plist-get report :kind)))
         (progress (plist-get report :progress))
         (question
          (and (eq state 'blocked)
               (or (emacsvox-terminal--program-field field)
                   (and (or (equal id (plist-get old :id))
                            (eq (plist-get old :source) 'display))
                        (plist-get old :question)))))
         (same (and (equal id (plist-get old :id))
                    (eq source (plist-get old :source))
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
    (when (memq state '(working blocked done error cancelled))
      (setq emacsvox-terminal--program
            (list :id id :source source :state state :kind kind :progress percent
                  :question question
                  :text (unless (eq source 'report) (plist-get report :text))
                  :app (emacsvox-terminal--program-field (plist-get report :app))
                  :title (emacsvox-terminal--program-field (plist-get report :title))
                  :msg (emacsvox-terminal--program-field (plist-get report :msg))))
      (cond
       (question (emacsvox-terminal--cancel-program) nil)
       ((eq state 'working)
        (unless (and same (eql percent (plist-get old :progress))) 'progress))
       ((not same) 'attention)))))

(defun emacsvox-terminal--record-question (text &optional field)
  "Record FIELD and return TEXT with any repeated percentage removed.
Without a separate FIELD, the last line of TEXT supplies the question.
The caller has already excluded typed answers and concealed cells."
  (let* ((old emacsvox-terminal--program)
         (waiting (and (eq (plist-get old :source) 'report)
                       (eq (plist-get old :state) 'blocked))))
    (prog1 (emacsvox-terminal--without-reported-percentage text)
      (emacsvox-terminal--record-program
       (and waiting (plist-get old :id))
       (if waiting old '(:state blocked :kind question))
       (if waiting 'report 'display)
       (or field (car (last (split-string text "\n"))))))))

(defun emacsvox-terminal--record-shell (status text)
  "Reconcile shell STATUS and its spoken TEXT with the current task.
A running mark may be delivered with the first report or question."
  (when (and (memq status '(running success failure))
             (not (emacsvox-terminal--program-result-p status))
             (not (and (eq status 'running) emacsvox-terminal--program
                       (not (eq (plist-get emacsvox-terminal--program :source) 'shell)))))
    (emacsvox-terminal--record-program
     nil (list :state (pcase status ('success 'done) ('failure 'error) (_ 'working))
               :text text)
     'shell)))

(defun emacsvox-terminal--returned-to-shell ()
  "Retire stale progress and questions on a verified return to the shell.
A prompt alone says nothing about whether the command succeeded."
  (when (memq (plist-get emacsvox-terminal--program :state) '(working blocked))
    (emacsvox-terminal--clear-program)))

(defun emacsvox-terminal--program-result-p (status)
  "Whether shell STATUS confirms the program's explicit result."
  (and (eq (plist-get emacsvox-terminal--program :source) 'report)
       (pcase (plist-get emacsvox-terminal--program :state)
         ('error (eq status 'failure))
         ('done (eq status 'success)))))

(defun emacsvox-terminal--progress-due-p ()
  "Whether the current reading has advanced enough to be worth hearing."
  (when-let* ((percent (plist-get emacsvox-terminal--program :progress)))
    (let ((last (or emacsvox-terminal--program-announced 0)))
      (pcase emacsvox-eat-progress-feedback
        ('off nil)
        ((or 'periodic 'detailed) (and (> percent 0) (/= last percent)))
        (_ (or (>= (- percent last) emacsvox-terminal--progress-step)
               (and (= percent 100) (< last 100))))))))

(defun emacsvox-terminal--progress-delay (now last)
  "Return the remaining delay at NOW after the LAST spoken update."
  (let ((interval (pcase emacsvox-eat-progress-feedback
                    ('periodic emacsvox-eat-progress-interval)
                    ('detailed 0.5)
                    (_ emacsvox-eat--status-minimum-interval))))
    (max 0.0 (- interval (max 0.0 (- now last))))))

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

(defun emacsvox-terminal--without-reported-percentage (content)
  "Remove a redundant status row from CONTENT, keeping surrounding text."
  (if (plist-get emacsvox-terminal--program :progress)
      (string-join (seq-remove #'emacsvox-terminal--reported-percentage-p
                               (split-string content "\n"))
                   "\n")
    content))

(provide 'emacsvox-eat-program)
;;; emacsvox-eat-program.el ends here
