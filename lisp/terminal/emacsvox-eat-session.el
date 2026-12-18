;;; emacsvox-eat-session.el --- Terminal scope and foreground checks  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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

;; Keep process identity and foreground checks available to input and
;; output without loading the integration or installing hooks.

;;; Code:

(defvar eat-terminal)
(defvar eat--line-mode)
(defvar emacsvox-eat-autospeak)
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-live-p "eat" (object))

(defvar-local emacsvox-eat--generation 0
  "Monotonic identity for the current EAT terminal presentation.")

(defvar-local emacsvox-eat--update-serial 0
  "Monotonic serial number for observed EAT screen updates.")

(defvar-local emacsvox-eat--active-process nil
  "Process associated with the current EAT generation.")

(defvar-local emacsvox-eat--exit-follow-window nil
  "Window following the cursor before final output, or `review' if none.")

(defvar-local emacsvox-eat--terminal-id nil
  "Process-local integer used in replaceable EAT delivery keys.")

(defvar emacsvox-eat--next-terminal-id 0
  "Next process-local identifier for an initialized EAT buffer.")

(defvar-local emacsvox-eat--alternate-screen-editing 'automatic
  "Policy for alternate editing, automatic, t to opt in, or nil to opt out.")

(defvar-local emacsvox-eat--secure-input-active-p nil
  "Non-nil while EAT is reading and sending protected terminal input.")

(defvar-local emacsvox-eat--alternate-screen-output 'automatic
  "Policy for alternate output, automatic, t to opt in, or nil to opt out.")

(defvar-local emacsvox-eat-application-profile 'terminal
  "Speech profile handling the current EAT input, either `terminal' or `vim'.")

(defvar-local emacsvox-eat--interpretation-paused nil
  "Whether automatic screen and raw input feedback are paused for this process.")

(defconst emacsvox-eat--navigation-timeout 0.75
  "Seconds terminal navigation intent may be correlated with screen changes.")

(defconst emacsvox-eat--completion-timeout 2.0
  "Seconds a terminal-side completion may await compatible remote output.")

(defconst emacsvox-eat--deletion-timeout 0.75
  "Seconds a visible terminal deletion may await a rendered result.")

(defun emacsvox-eat--terminal-delivery-key (kind)
  "Return a stable replacement key for terminal presentation KIND."
  (unless emacsvox-eat--terminal-id
    (setq emacsvox-eat--next-terminal-id
          (1+ emacsvox-eat--next-terminal-id)
          emacsvox-eat--terminal-id emacsvox-eat--next-terminal-id))
  (list 'eat kind emacsvox-eat--terminal-id emacsvox-eat--generation))

(defun emacsvox-eat--terminal-buffer-p ()
  "Return non-nil for a normal or active Eshell-embedded EAT terminal."
  (or (derived-mode-p 'eat-mode)
      (and (derived-mode-p 'eshell-mode)
           eat-terminal
           (eat-term-live-p eat-terminal))))

(defun emacsvox-eat--selected-buffer-p ()
  "Return non-nil when the current EAT buffer is selected."
  (eq (current-buffer) (window-buffer (selected-window))))

(defun emacsvox-eat--foreground-p ()
  "Return non-nil when this terminal owns detectable keyboard focus.
On displays reporting unknown focus, selected-window ownership suffices."
  (and (emacsvox-eat--selected-buffer-p)
       (not (active-minibuffer-window))
       (or (not (display-graphic-p))
           (not (null (frame-focus-state (selected-frame)))))))

(defun emacsvox-eat--following-live-p ()
  "Return non-nil when the selected EAT window follows its live cursor.
Editable line-mode input after the terminal extent also counts as live.
EAT exposes its line-mode state through the minor-mode variable."
  (and (emacsvox-eat--selected-buffer-p)
       (eat-term-live-p eat-terminal)
       (if emacsvox-eat--exit-follow-window
           (eq emacsvox-eat--exit-follow-window (selected-window))
         (or (= (eat-term-display-cursor eat-terminal)
                (window-point (selected-window)))
             (and (bound-and-true-p eat--line-mode)
                  (>= (window-point (selected-window))
                      (eat-term-end eat-terminal)))))))

(defun emacsvox-eat--automatic-eligible-p ()
  "Return non-nil when new automatic terminal feedback is eligible."
  (and emacsvox-eat-autospeak
       (not emacsvox-eat--interpretation-paused)
       (emacsvox-eat--foreground-p)
       (emacsvox-eat--following-live-p)))

(defun emacsvox-eat--reset-display-scope (protected)
  "End any exit observation and enter or leave PROTECTED input.
A display retained across this boundary cannot establish live follow."
  (setq emacsvox-eat--exit-follow-window nil
        emacsvox-eat--secure-input-active-p protected))

(defun emacsvox-eat--remember-exit-position ()
  "Remember live follow before EAT renders the first chunk at process exit.
During shutdown EAT drains queued output without synchronizing window
point.  A later chunk can also move the cursor back onto a review point."
  (when (and (not emacsvox-eat--exit-follow-window)
             (processp emacsvox-eat--active-process)
             (memq (process-status emacsvox-eat--active-process) '(exit signal))
             (derived-mode-p 'eat-mode))
    (setq emacsvox-eat--exit-follow-window
          (if (and (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p))
              (selected-window)
            'review))))

(provide 'emacsvox-eat-session)
;;; emacsvox-eat-session.el ends here
