;;; emacsvox-terminal-completion.el --- Track terminal completions  -*- lexical-binding: t; -*-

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

;; Save the screen at Tab until the request ends.  Keep the most
;; recent candidate list for review and compare it with the next one.

;;; Code:

(require 'emacsvox-terminal-clock)
(require 'emacsvox-terminal-feedback)
(require 'emacsvox-terminal-output)

(defvar-local emacsvox-terminal--completion-snapshot nil
  "Screen before Tab, its generation and the time limit for the reply.")

(defvar-local emacsvox-terminal--last-completion-output nil
  "Most recent candidate list or help rows retained for review.")

(defun emacsvox-terminal--begin-completion (screen)
  "Wait for a reply to Tab at SCREEN."
  (let ((now (float-time)))
    (setq emacsvox-terminal--completion-snapshot
          (list :generation emacsvox-terminal--generation :screen screen
                :started-at now :deadline (+ now emacsvox-terminal--completion-timeout))))
  (emacsvox-terminal--arm 'emacsvox-terminal--completion-timer
                          emacsvox-terminal--completion-timeout nil
                          #'emacsvox-terminal--completion-deadline))

(defun emacsvox-terminal--cancel-completion (&optional reset)
  "Cancel pending completion and on RESET forget earlier candidate lists."
  (when reset (setq emacsvox-terminal--last-completion-output nil))
  (emacsvox-terminal--disarm 'emacsvox-terminal--completion-timer)
  (setq emacsvox-terminal--completion-snapshot nil))

(defun emacsvox-terminal--completion-deadline ()
  "Retire the unanswered Tab without replacing a newer decision."
  (emacsvox-terminal--cancel-completion)
  (when (memq (emacsvox-terminal--decision-reason) '(nil completion-pending))
    (emacsvox-terminal--diagnose-output 'retained 'completion-unconfirmed)))

(defun emacsvox-terminal--completion-pending-p ()
  "Check for a pending Tab without resolving its deadline during a redraw."
  (not (null emacsvox-terminal--completion-snapshot)))

(defun emacsvox-terminal--completion-current-p ()
  "Return non-nil when the terminal completion transaction is current."
  (when-let* ((snapshot emacsvox-terminal--completion-snapshot))
    (cond
     ((/= (plist-get snapshot :generation) emacsvox-terminal--generation)
      (emacsvox-terminal--cancel-completion) nil)
     ((<= (float-time) (plist-get snapshot :deadline)) t)
     (t (emacsvox-terminal--completion-deadline) nil))))

(defun emacsvox-terminal--current-completion-screen ()
  "Return the screen before Tab while its reply can still arrive."
  (when (emacsvox-terminal--completion-current-p)
    (plist-get emacsvox-terminal--completion-snapshot :screen)))

(defun emacsvox-terminal--retained-completion ()
  "Return the latest confirmed list for review."
  emacsvox-terminal--last-completion-output)

(defun emacsvox-terminal--completion-signature (completion)
  "Return normalised items or whole help rows for comparing COMPLETION."
  (let ((layout (plist-get completion :layout)))
    (list layout
          (mapcar (lambda (text)
                    (string-trim-right (emacsvox-terminal--sanitize-output-row text)))
                  (plist-get completion (if (eq layout 'items) :items :rows))))))

(defun emacsvox-terminal--accept-completion-output (completion)
  "Retain COMPLETION for review and flag repeats for automatic speech only."
  (emacsvox-terminal--cancel-completion)
  (let ((repeated (and emacsvox-terminal--last-completion-output
                       (equal (emacsvox-terminal--completion-signature completion)
                              (emacsvox-terminal--completion-signature
                               emacsvox-terminal--last-completion-output)))))
    (setq emacsvox-terminal--last-completion-output completion)
    (if repeated `(:repeated t ,@completion) completion)))

(provide 'emacsvox-terminal-completion)
;;; emacsvox-terminal-completion.el ends here
