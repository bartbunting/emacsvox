;;; emacsvox-terminal-clock.el --- Schedule checks for one terminal and frame  -*- lexical-binding: t; -*-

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

;; Use one timer per kind of pending work.  Only the active timer may
;; finish that work.  Keep a delayed response with its original frame.

;;; Code:

(require 'emacsvox-terminal-session)

(declare-function emacsvox-frame-speech-endpoint "emacsvox-frame-speech" (&optional frame))
(declare-function emacsvox-frame-speech-call "emacsvox-frame-speech" (endpoint function &rest args))

(defconst emacsvox-terminal--quiescence-delay 0.06
  "Seconds of quiet that finish one terminal screen update burst.")

(defconst emacsvox-terminal--quiescence-maximum-delay 0.25
  "Maximum seconds a continuous terminal update burst may postpone classification.")

(defun emacsvox-terminal--burst-remaining (now started-at)
  "Return the time left at NOW for a burst that began at STARTED-AT.
A new burst or a clock that moved back gets the full interval."
  (let ((elapsed (max 0.0 (- now (or started-at now)))))
    (max 0.0 (- emacsvox-terminal--quiescence-maximum-delay elapsed))))

(defvar-local emacsvox-terminal--quiescence-timer nil
  "Timer waiting to finish the current terminal update burst.")

(defvar-local emacsvox-terminal--background-output-timer nil
  "Timer waiting to finish one monitored background-output burst.")

(defvar-local emacsvox-terminal--program-timer nil
  "Pending program report, including updates with no screen redraw.")

(defvar-local emacsvox-terminal--completion-timer nil
  "Timer that expires `emacsvox-terminal--completion-snapshot'.")

(defvar-local emacsvox-terminal--deletion-timer nil
  "Timer that resolves an unobserved terminal deletion with a cue.")

(defvar-local emacsvox-terminal--activity-timer nil
  "Timer that limits recognition of the active reader's reply.")

(defvar-local emacsvox-terminal--editor-expiry nil
  "Timer that releases delivered keys after a quiet editor.")

(defvar-local emacsvox-terminal--editor-quiet-timer nil
  "Timer for feedback about a confirmed editor action with no redraw.")

(defun emacsvox-terminal--speech-origin ()
  "Capture the selected frame and its current speech attachment."
  (cons (selected-frame)
        (and (fboundp 'emacsvox-frame-speech-endpoint)
             (emacsvox-frame-speech-endpoint))))

(defun emacsvox-terminal--origin-current-p (origin)
  "Whether ORIGIN still names this frame and the same attachment."
  (and (eq (car origin) (selected-frame))
       (eq (cdr origin) (and (fboundp 'emacsvox-frame-speech-endpoint)
                             (emacsvox-frame-speech-endpoint)))))

(defun emacsvox-terminal--call-at-origin (origin stale function &rest arguments)
  "Run FUNCTION with ARGUMENTS at ORIGIN, or run STALE for local cleanup.
An attachment can be offline even if the frame still holds its handle.
The speech router checks that handle.  A nil result from FUNCTION still
counts as a completed call."
  (let (ran)
    (when (emacsvox-terminal--origin-current-p origin)
      (if (fboundp 'emacsvox-frame-speech-call)
          (emacsvox-frame-speech-call
           (cdr origin)
           (lambda ()
             (setq ran t)
             (apply function arguments)))
        (unless (cdr origin)
          (setq ran t)
          (apply function arguments))))
    (unless ran (funcall stale))))

(defun emacsvox-terminal--disarm (slot)
  "Cancel the current buffer's timer in SLOT and invalidate its callback."
  (when-let* ((timer (symbol-value slot)))
    (set slot nil)
    (when (timerp timer) (cancel-timer timer))))

(defun emacsvox-terminal--fire-check (buffer generation current origin stale function args)
  "Check BUFFER, GENERATION and whether CURRENT still owns the timer.
Run FUNCTION with ARGS at ORIGIN.  STALE supplies local cleanup when the
attachment has expired.  A check without STALE never produces speech."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (= generation emacsvox-terminal--generation) (funcall current))
        (if stale
            (apply #'emacsvox-terminal--call-at-origin origin stale function args)
          (apply function args))))))

(defun emacsvox-terminal--arm (slot seconds stale function &rest args)
  "Replace the pending check in this buffer's SLOT after SECONDS.
FUNCTION receives ARGS only while this exact timer owns SLOT.  A second
request can have the same screen serial, arguments and deadline.  STALE
is the cleanup to use if the original speech destination has gone away.
Use nil for a check that only releases state."
  (emacsvox-terminal--disarm slot)
  (let (timer)
    (setq timer (run-at-time seconds nil #'emacsvox-terminal--fire-check
                             (current-buffer) emacsvox-terminal--generation
                             (lambda () (eq timer (symbol-value slot)))
                             (and stale (emacsvox-terminal--speech-origin)) stale function args))
    (set slot timer)))

(provide 'emacsvox-terminal-clock)
;;; emacsvox-terminal-clock.el ends here
