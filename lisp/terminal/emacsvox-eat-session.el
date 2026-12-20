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

(defvar emacsvox-eat-autospeak)

(defvar-local emacsvox-terminal--adapter nil
  "Operations supplied by the attached terminal, or nil outside a session.
:name identifies the emulator in review.  :owns-buffer reports whether
terminal commands apply here, including after exit.  :live tests input
availability.  :cursor returns a position, :cursor-end converts that
position to the boundary after the last rendered character.  :following
tests whether the selected window tracks live input and :alternate
identifies the alternate grid.  :capture returns a data-only view.
:wrap checks a newline at a given width, or a recorded wrap for nil width.

Optional :display-end and :draft-start locate live editable boundaries.
:paste-bounds returns (BEGIN DISPLAY END) for a verifiable submission.
:replaces-rows indicates that a repaint can move an echo marker.
:before-submit and :remember-boundary let collectors record evidence
before a raw submission and after a settled output row, respectively.
:plain-face is the default font to ignore.  :face-trait interprets a
renderer face for speech.  Captured styles keep their original names.")

(defun emacsvox-terminal--attach (adapter)
  "Check ADAPTER once before attaching it to the current buffer."
  (unless (stringp (plist-get adapter :name))
    (error "Missing terminal adapter name"))
  (dolist (key '(:owns-buffer :live :cursor :cursor-end :following :alternate :capture :wrap))
    (unless (functionp (plist-get adapter key))
      (error "Missing %s terminal operation %s" (plist-get adapter :name) key)))
  (setq-local emacsvox-terminal--adapter adapter))

(defun emacsvox-terminal--attached-p (&optional adapter)
  "Whether this buffer has a terminal adapter, specifically ADAPTER if given."
  (if adapter (eq emacsvox-terminal--adapter adapter)
    (not (null emacsvox-terminal--adapter))))

(defun emacsvox-terminal--property (key)
  "Return the attached terminal's property KEY."
  (plist-get emacsvox-terminal--adapter key))

(defun emacsvox-terminal--call (operation &rest args)
  "Call the current terminal's OPERATION with ARGS if available."
  (when-let* ((fn (emacsvox-terminal--property operation)))
    (apply fn args)))

(defun emacsvox-terminal--name ()
  "Return the selected emulator's name for explicit review."
  (or (emacsvox-terminal--property :name) "Terminal"))

(defun emacsvox-terminal--live-p ()
  "Whether this buffer can still accept terminal input."
  (emacsvox-terminal--call :live))

(defun emacsvox-terminal--cursor ()
  "Read the rendered cursor independently of input eligibility."
  (emacsvox-terminal--call :cursor))

(defun emacsvox-terminal--alternate-p ()
  "Whether the live terminal is displaying the alternate screen."
  (emacsvox-terminal--call :alternate))

(defvar-local emacsvox-eat--generation 0
  "Monotonic identity for the current EAT terminal presentation.")

(defvar-local emacsvox-eat--update-serial 0
  "Monotonic serial number for observed EAT screen updates.")

(defvar-local emacsvox-eat--active-process nil
  "Confirmed child or event pipe associated with the current terminal.")

(defun emacsvox-terminal--process-result (process)
  "Return the status and exit or signal number for an Emacs child PROCESS."
  (let ((status (process-status process)))
    (cons status (when (memq status '(exit signal)) (process-exit-status process)))))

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
  "Reader handling the current EAT input, `terminal', `vim' or `nano'.")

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
  "Whether the current buffer owns a terminal reader session."
  (emacsvox-terminal--call :owns-buffer))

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
  "Whether the selected terminal follows its live cursor or editable draft."
  (and (emacsvox-eat--selected-buffer-p)
       (emacsvox-terminal--call :following)))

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
             (memq (process-status emacsvox-eat--active-process) '(exit signal)))
    (setq emacsvox-eat--exit-follow-window
          (if (and (emacsvox-eat--foreground-p) (emacsvox-eat--following-live-p))
              (selected-window)
            'review))))

(provide 'emacsvox-eat-session)
;;; emacsvox-eat-session.el ends here
