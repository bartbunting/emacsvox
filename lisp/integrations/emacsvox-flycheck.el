;;; emacsvox-flycheck.el --- Speech-enable FLYCHECK -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop flycheck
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
;; FLYCHECK == On-the-fly checking.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-messages)

;;;  Map faces

(voice-setup-add-map
 '(
   (flycheck-warning voice-animate)
   (flycheck-error voice-bolden)
   (flycheck-info voice-monotone-extra)
   (flycheck-error-list-highlight-at-point voice-bolden-extra)
   (flycheck-error-list-highlight voice-bolden-medium)
   (flycheck-error-list-line-number voice-lighten)
   (flycheck-error-list-info voice-monotone-extra)
   (flycheck-error-list-warning voice-animate)
   (flycheck-error-list-error voice-bolden)))

;;;  Advice interactive commands.

(defun emacsvox-flycheck--navigate (command original &rest arguments)
  "Read the diagnostic displayed by COMMAND running ORIGINAL with ARGUMENTS."
  (if (ems-interactive-p command)
      (emacsvox--navigate-diagnostic
       'flycheck original arguments 'flycheck-error 'flycheck-eldoc-function)
    (apply original arguments)))

(defvar flycheck-error-list-buffer)

(defun emacsvox-flycheck--confirmed (text)
  "Read TEXT together with the completion cue."
  (emacsvox-aural-submit
   text :module 'flycheck :occasion 'state-change :facts '(:events (operation-completed))
   :compatibility-actions (list (emacsvox-aural-compatibility-icon 'task-done))))

(defun emacsvox--advice-flycheck-list-errors-after (&rest _)
  "Identify the displayed listing without assuming a window layout."
  (when (ems-interactive-p 'flycheck-list-errors)
    (when-let* ((window (get-buffer-window flycheck-error-list-buffer t)))
      (emacsvox-flycheck--confirmed
       (if (eq window (selected-window)) "Displayed error listing."
         "Displayed error listing in other window.")))))

(defun emacsvox-flycheck--status (status)
  "Report a successful explicit check once, at its final STATUS.
Flycheck reports running again for a chained checker.  A new check
clears the previous results with a not-checked status first."
  (unless (eq status 'running)
    (remove-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status t)
    (when (and (eq status 'finished) (eq (current-buffer) (window-buffer)))
      ;; A feedback failure must leave Flycheck free to finish updating.
      (condition-case err
          (emacsvox-aural-submit-notification
           nil :module 'flycheck :facts '(:events (operation-completed))
           :delivery-policy 'ordered
           :compatibility-actions (list (emacsvox-aural-compatibility-icon 'task-done)))
        (error
         (emacsvox-aural-diagnostic-log-event
          'flycheck-feedback-error :condition (car err)))))))

(defun emacsvox-flycheck--queued-status (status)
  "Follow a requested recheck past the previous check's final STATUS."
  (unless (bound-and-true-p flycheck-deferred-syntax-check)
    (remove-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--queued-status t)
    ;; Flycheck clears the deferred flag and the old results before
    ;; starting the queued check.  An explicit replacement tracks itself.
    (when (and (eq status 'not-checked) (bound-and-true-p flycheck-mode)
               (not (eq ems--interactive-fn-name 'flycheck-buffer)))
      (add-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status nil t))))

(defun emacsvox-flycheck--after-deferred-check (&rest _)
  "Forget a queued request that Flycheck declined without reporting a status."
  (when (and (not (bound-and-true-p flycheck-deferred-syntax-check))
             (memq #'emacsvox-flycheck--queued-status
                   (bound-and-true-p flycheck-status-changed-functions)))
    (remove-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--queued-status t)))

(defun emacsvox--advice-flycheck-buffer-after (&rest _)
  "Distinguish a running check from an immediate result or refusal."
  (when (ems-interactive-p 'flycheck-buffer)
    (pcase (bound-and-true-p flycheck-last-status-change)
      ('running
       (if (bound-and-true-p flycheck-deferred-syntax-check)
           (progn
             (remove-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status t)
             (add-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--queued-status nil t))
         (add-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status nil t))
       (tts-speak "Checking buffer."))
      ('finished (emacsvox-icon 'task-done)))))

(defun emacsvox--advice-flycheck-clear-around (original &rest arguments)
  "Confirm errors cleared by ORIGINAL with ARGUMENTS."
  (let ((report (and (ems-interactive-p 'flycheck-clear)
                     (or (bound-and-true-p flycheck-current-errors)
                         (bound-and-true-p flycheck-overlays-to-delete)))))
    (prog1 (apply original arguments)
      (when (and report (not (bound-and-true-p flycheck-current-errors)))
        (emacsvox-flycheck--confirmed "Cleared errors")))))

(defun emacsvox--advice-flycheck-compile-after (&rest _)
  "Report the launch.  Compilation's own exit hook handles the result."
  (when (ems-interactive-p 'flycheck-compile)
    (tts-speak "Compiling buffer")))

(defun emacsvox--advice-flycheck-error-list-refresh-after (&rest _)
  "speak."
  (when (ems-interactive-p 'flycheck-error-list-refresh)
    (emacsvox-icon 'task-done) (tts-speak "Refreshed errors")))

(defconst emacsvox-flycheck--advice
  '((flycheck-list-errors
     emacsvox--advice-flycheck-list-errors-after)
    (flycheck-buffer emacsvox--advice-flycheck-buffer-after)
    (flycheck-perform-deferred-syntax-check emacsvox-flycheck--after-deferred-check)
    (flycheck-clear emacsvox--advice-flycheck-clear-around :around)
    (flycheck-compile emacsvox--advice-flycheck-compile-after)
    (flycheck-error-list-refresh
     emacsvox--advice-flycheck-error-list-refresh-after))
  "Current Flycheck targets and their native advice functions.")

(defun emacsvox-flycheck--install-advice ()
  "Install advice after the optional Flycheck package loads."
  (dolist (command '(flycheck-next-error flycheck-previous-error flycheck-first-error))
    (when (and (fboundp command) (not (advice-member-p 'emacsvox command)))
      (advice-add command :around (apply-partially #'emacsvox-flycheck--navigate command)
                  '((name . emacsvox)))))
  (dolist (entry emacsvox-flycheck--advice)
    (pcase-let ((`(,target ,function . ,where) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target (or (car where) :after) function '((name . emacsvox)))))))

(with-eval-after-load 'flycheck
  (emacsvox-flycheck--install-advice))

(provide 'emacsvox-flycheck)
;;; emacsvox-flycheck ends here

;;; emacsvox-flycheck.el ends here
