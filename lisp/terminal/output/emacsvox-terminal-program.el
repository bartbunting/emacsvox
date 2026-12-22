;;; emacsvox-terminal-program.el --- Interpret reported terminal program status  -*- lexical-binding: t; -*-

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

(require 'emacsvox-terminal-clock)
(require 'emacsvox-terminal-output)

(defvar emacsvox-terminal-progress-feedback)
(defvar emacsvox-terminal-progress-interval)

(defconst emacsvox-terminal--status-minimum-interval 1.5
  "Minimum seconds between ordinary status or milestone updates.")

(defconst emacsvox-terminal--progress-step 10
  "Percentage points between spoken progress updates.")

(defvar-local emacsvox-terminal--program nil
  "Current task and its evidence from a report, the display or the shell.")

(defvar-local emacsvox-terminal--program-announced nil
  "Last percentage presented for this task, or t for a change of state.")

(defun emacsvox-terminal--pending-report ()
  "Identify a delayed program report without retaining its content."
  (when emacsvox-terminal--program-timer
    (if (eq (plist-get emacsvox-terminal--program :state) 'working) 'progress 'report)))

(defun emacsvox-terminal--cancel-program ()
  "Withdraw the pending announcement without losing review information."
  (emacsvox-terminal--disarm 'emacsvox-terminal--program-timer))

(defun emacsvox-terminal--clear-program ()
  "End this task without inferring success from a cleared indicator."
  (emacsvox-terminal--cancel-program)
  (setq emacsvox-terminal--program nil
        emacsvox-terminal--program-announced nil))

(defun emacsvox-terminal--program-field (value)
  "Bound untrusted VALUE before copying it for explicit review."
  (when (stringp value)
    (let ((text (string-trim
                 (emacsvox-terminal--sanitize-output-row
                  (substring-no-properties
                   value 0 (min (length value) (1+ emacsvox-terminal--maximum-review-characters)))))))
      (unless (string-empty-p text) text))))

(defun emacsvox-terminal--program-label ()
  "Describe the current state without quoting a private report message."
  (let ((progress (plist-get emacsvox-terminal--program :progress)))
    (pcase (plist-get emacsvox-terminal--program :state)
      ('working
       (if progress
           (string-join (delq nil (list (plist-get emacsvox-terminal--program :stage)
                                       (format "%s percent" progress))) ", ")
         "Working"))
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
                           (format "%s percent" (plist-get report :progress)))
                      (plist-get report :msg)
                      (plist-get report :question))))
     ". ")))

(defun emacsvox-terminal--record-program (id report &optional source display)
  "Record task ID and REPORT from SOURCE, returning the kind of change.
SOURCE defaults to a program report.  DISPLAY can confirm the same
wait with a visible question or supply a numeric reading.  The shell
can confirm a result.  Changes to review details alone stay quiet."
  (let* ((old emacsvox-terminal--program)
         (source (or source 'report))
         (display (if (eq source 'display) report display))
         (state (plist-get report :state))
         (kind (and (eq state 'blocked) (plist-get report :kind)))
         (progress (or (plist-get display :progress) (plist-get report :progress)))
         (stage (plist-get display :stage))
         (question (and (eq state 'blocked)
                        (emacsvox-terminal--program-field (plist-get display :question))))
         (percent (and (numberp progress) (<= 0 progress 100) progress))
         (same (and (eq state (plist-get old :state))
                    (eq kind (plist-get old :kind))
                    (or (and (equal id (plist-get old :id))
                             (eq source (plist-get old :source))
                             ;; A direct figure can take over from a named
                             ;; display row without starting another stage.
                             (or (null display) (equal stage (plist-get old :stage))))
                        ;; A matching report can arrive just after a repaint.
                        (and (eq source 'report) (eq (plist-get old :source) 'display)
                             percent (plist-get old :progress) (= percent (plist-get old :progress)))))))
    ;; A new stage can restart its count without changing the task ID.
    ;; Allow estimates to fluctuate by a few points without repeating them.
    (when (or (not same) (and (eq state 'working) (not percent))
              (and (eq state 'working) percent (numberp emacsvox-terminal--program-announced)
                   (>= (- emacsvox-terminal--program-announced percent)
                       emacsvox-terminal--progress-step)))
      (emacsvox-terminal--clear-program))
    (when (memq state '(working blocked done error cancelled))
      (setq emacsvox-terminal--program
            (list :id id :source source :state state :kind kind :progress percent
                  :question question :stage stage
                  :spoken-at (and (eq state 'working) (eq (plist-get old :state) 'working)
                                  (or same (equal id (plist-get old :id))) (plist-get old :spoken-at))
                  :row (plist-get display :row)
                  :text (unless (eq source 'report) (plist-get report :text))
                  :app (emacsvox-terminal--program-field (plist-get report :app))
                  :title (emacsvox-terminal--program-field (plist-get report :title))
                  :msg (emacsvox-terminal--program-field (plist-get report :msg))))
      (cond
       (question (emacsvox-terminal--cancel-program) nil)
       ((eq state 'working)
        (unless (and same (eql percent (plist-get old :progress))) 'progress))
       ((not same) 'attention)))))

(defun emacsvox-terminal--record-report (id report)
  "Keep visible evidence while REPORT still describes the same task ID.
An update to a program's message can leave the meter or question on
screen.  A new reason for waiting needs its own announcement."
  (let* ((old emacsvox-terminal--program)
         (visible (eq (plist-get old :source) 'display))
         (state (plist-get report :state))
         (display
          (when (and (eq state (plist-get old :state))
                     (or visible (equal id (plist-get old :id))))
            (pcase state
              ('working (and (not (plist-get report :progress)) (plist-get old :row) old))
              ('blocked
               (when (or visible (eq (plist-get old :kind) (plist-get report :kind)))
                 (list :question (plist-get old :question))))))))
    (emacsvox-terminal--record-program id report 'report display)))

(defun emacsvox-terminal--record-meter (reading)
  "Reconcile the visible READING with a program's own report.
A report takes precedence.  A program can identify itself and say
it is working while giving percentages only on the display."
  (let ((current emacsvox-terminal--program))
    (cond
     ((not (eq (plist-get current :source) 'report))
      (emacsvox-terminal--record-program nil reading 'display))
     ((and (eq (plist-get current :state) 'working)
           (or (not (plist-get current :progress)) (plist-get current :row)))
      (emacsvox-terminal--record-program (plist-get current :id) current 'report reading)))))

(defun emacsvox-terminal--record-question (text &optional field)
  "Record FIELD and return TEXT with any repeated percentage removed.
Without a separate FIELD, the last line of TEXT supplies the question.
The caller has already excluded typed answers and concealed cells."
  (let* ((old emacsvox-terminal--program)
         (display (list :state 'blocked :kind 'question
                        :question (or field (car (last (split-string text "\n"))))))
         (waiting (and (eq (plist-get old :source) 'report)
                       (eq (plist-get old :state) 'blocked))))
    (prog1 (emacsvox-terminal--without-reported-percentage text)
      (if waiting
          (emacsvox-terminal--record-program (plist-get old :id) old 'report display)
        (emacsvox-terminal--record-program nil display 'display)))))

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

(defun emacsvox-terminal--check-meter (rows)
  "Expire a visible meter when its row in ROWS has been replaced.
The end of a progress display is independent of the command's result."
  (when-let* ((row (plist-get emacsvox-terminal--program :row))
              ((not (emacsvox-terminal--read-percentage (nth row rows)))))
    (if (eq (plist-get emacsvox-terminal--program :source) 'report)
        (emacsvox-terminal--record-program
         (plist-get emacsvox-terminal--program :id)
         (plist-put (copy-sequence emacsvox-terminal--program) :progress nil))
      (emacsvox-terminal--clear-program))))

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
      (pcase emacsvox-terminal-progress-feedback
        ('off nil)
        ((or 'periodic 'detailed) (and (> percent 0) (/= last percent)))
        (_ (or (>= (- percent last) emacsvox-terminal--progress-step)
               (and (= percent 100) (< last 100))))))))

(defun emacsvox-terminal--progress-delay (now)
  "Return the remaining delay at NOW since this task's last spoken update."
  (let ((interval (pcase emacsvox-terminal-progress-feedback
                    ('periodic emacsvox-terminal-progress-interval)
                    ('detailed 0.5)
                    (_ emacsvox-terminal--status-minimum-interval))))
    (if-let* ((last (plist-get emacsvox-terminal--program :spoken-at)))
        (max 0.0 (- interval (max 0.0 (- now last))))
      0)))

(defun emacsvox-terminal--program-presented ()
  "Remember the state or milestone just selected for speech."
  (setq emacsvox-terminal--program-announced
        (if (eq (plist-get emacsvox-terminal--program :state) 'working)
            (progn
              (setf (plist-get emacsvox-terminal--program :spoken-at) (float-time))
              (plist-get emacsvox-terminal--program :progress))
          t)))

(defun emacsvox-terminal--reported-percentage-p (text)
  "Whether TEXT only repeats the percentage this program reports.
A line containing a question, a name or other information stays audible."
  (when-let* ((percent (plist-get emacsvox-terminal--program :progress))
              (reading (emacsvox-terminal--read-percentage text)))
    (and (= percent (plist-get reading :progress))
         (or (null (plist-get reading :stage))
             (equal (plist-get reading :stage)
                    (plist-get emacsvox-terminal--program :stage))))))

(defun emacsvox-terminal--without-reported-percentage (content)
  "Remove a redundant status row from CONTENT, keeping surrounding text."
  (if (plist-get emacsvox-terminal--program :progress)
      (string-join (seq-remove #'emacsvox-terminal--reported-percentage-p
                               (split-string content "\n"))
                   "\n")
    content))

(provide 'emacsvox-terminal-program)
;;; emacsvox-terminal-program.el ends here
