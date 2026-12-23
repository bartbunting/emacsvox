;;; emacsvox-terminal-recording.el --- Record one terminal interaction on request  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Explicit review arms one recording in the live terminal.  The clock
;; owns expiry.  Only validated decision categories and elapsed times
;; go into the recording.  Never retain an encoder, key, screen or reply.

;;; Code:

(require 'emacsvox-terminal-clock)
(require 'emacsvox-terminal-replay)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--recording nil
  "A single interaction, including its phase and newest events first.")

(defvar-local emacsvox-terminal--recording-timer nil
  "Timer that forgets an unused or completed recording.")

(defvar-local emacsvox-terminal--recording-formatter nil
  "Optional review function for one explicitly inspected recording.")

(defun emacsvox-terminal--take-recording ()
  "Retire the recording and return its events in observation order."
  (emacsvox-terminal--disarm 'emacsvox-terminal--recording-timer)
  (let ((recording emacsvox-terminal--recording))
    (setq emacsvox-terminal--recording nil
          emacsvox-terminal--recording-formatter nil)
    (when recording
      (plist-put recording :events (nreverse (plist-get recording :events))))))

(defun emacsvox-terminal--arm-recording (&optional formatter)
  "Allow one interaction in this terminal for up to one minute.
Keep FORMATTER separate from the recorded data and forget both together."
  (emacsvox-terminal--arm 'emacsvox-terminal--recording-timer 60 nil #'emacsvox-terminal--take-recording)
  (setq emacsvox-terminal--recording-formatter formatter
        emacsvox-terminal--recording (list :phase 'armed)))

(defun emacsvox-terminal--inspect-recording (review)
  "Let REVIEW resolve a still pending action before closing its record.
With no redraw, review itself can discover that a movement expired.
Do not reopen an interaction already closed by a later input."
  (when (eq (plist-get emacsvox-terminal--recording :phase) 'following)
    (setf (plist-get emacsvox-terminal--recording :phase) 'inspecting))
  (let (result)
    (unwind-protect (funcall review)
      (setq result (emacsvox-terminal--take-recording)))
    result))

(defun emacsvox-terminal--record-event (kind &rest facts)
  "Keep approved facts about KIND only during the recorded interaction.
FACTS never enter the buffer-local record directly.  Bound both the time
for a reply and the number of events on a rapidly refreshing screen."
  (let ((phase (plist-get emacsvox-terminal--recording :phase)))
    (when (or (eq phase 'following) (and (eq phase 'inspecting) (eq kind 'decision)))
      (let ((elapsed (- (float-time) (plist-get emacsvox-terminal--recording :start))))
        (cond
         ((or (< elapsed 0) (and (eq phase 'following) (> elapsed 4)))
          (setf (plist-get emacsvox-terminal--recording :phase) 'finished))
         ((zerop (plist-get emacsvox-terminal--recording :room))
          (setf (plist-get emacsvox-terminal--recording :phase) 'full))
         (t
          (when-let* ((event (apply #'emacsvox-terminal--decision-event kind facts)))
            (push (cons (round (* elapsed 1000)) event) (plist-get emacsvox-terminal--recording :events))
            (cl-decf (plist-get emacsvox-terminal--recording :room)))))))))

(defun emacsvox-terminal--diagnose-output (decision reason &optional interruption)
  "Remember output DECISION and REASON without retaining terminal text.
Keep optional INTERRUPTION with the reason for explicit review only.
These adapter decisions establish neither successful transport nor playback."
  ;; Collection can be ineligible on every alternate-screen refresh.
  ;; Preserve the last meaningful result across those routine checks.
  (unless (memq reason '(collection-ineligible no-ordinary-output))
    (emacsvox-terminal--remember-decision reason interruption))
  (when emacsvox-terminal--recording
    (emacsvox-terminal--record-event 'decision decision reason interruption))
  (when (fboundp 'emacsvox-aural-diagnostic-log-event)
    (emacsvox-aural-diagnostic-log-event
     'terminal-output-decision :decision decision :reason reason
     :terminal-id emacsvox-terminal--id
     :generation emacsvox-terminal--generation :update-serial emacsvox-terminal--update-serial)))

(defun emacsvox-terminal--begin-recorded-input (prefix)
  "Start timing a delivery or end capture before unrelated input.
A confirmed PREFIX can span several levels.  Start measuring the reply
at the final key so the time spent typing is excluded."
  (let ((phase (plist-get emacsvox-terminal--recording :phase)))
    (cond
     ((and phase (emacsvox-terminal--input-protected-p))
      (emacsvox-terminal--take-recording)
      nil)
     ((or (eq phase 'armed) (and (eq phase 'prefix) prefix))
      (setq emacsvox-terminal--recording (list :phase 'following :start (float-time) :events nil :room 64))
      (emacsvox-terminal--record-event (if prefix 'command 'input))
      (when emacsvox-terminal--interpretation-paused (emacsvox-terminal--record-event 'paused))
      t)
     ((memq phase '(prefix following))
      (setf (plist-get emacsvox-terminal--recording :phase) 'finished)
      nil))))

(defun emacsvox-terminal--record-send (send)
  "Time SEND once, preserving its return value and nonlocal exits."
  (emacsvox-terminal--record-event 'sending)
  (let (returned)
    (unwind-protect
        (prog1 (funcall send)
          (setq returned t)
          (emacsvox-terminal--record-event 'sent))
      (unless returned (emacsvox-terminal--record-event 'failed)))))

(defun emacsvox-terminal--record-prefix ()
  "Wait for the key belonging to a recognised multiplexer prefix."
  (emacsvox-terminal--record-event 'prefix)
  (when (eq (plist-get emacsvox-terminal--recording :phase) 'following)
    (setf (plist-get emacsvox-terminal--recording :phase) 'prefix)))

(provide 'emacsvox-terminal-recording)
;;; emacsvox-terminal-recording.el ends here
