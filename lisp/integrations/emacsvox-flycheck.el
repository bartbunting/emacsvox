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

(declare-function emacsvox-speak--present-source-line "emacsvox-speak")
(declare-function flycheck-error-line "flycheck")
(declare-function flycheck-error-p "flycheck")
(declare-function flycheck-related-location-line "flycheck")
(declare-function tabulated-list-get-id "tabulated-list")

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
(defvar flycheck-error-list-source-buffer)
(defvar-local emacsvox-flycheck--request-list nil
  "Error list that requested the pending check in this source buffer.")

(defun emacsvox-flycheck--list-command (command original &rest arguments)
  "Read the row or source selected by COMMAND running ORIGINAL with ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((listing (current-buffer))
           (start (point))
           (tick (buffer-chars-modified-tick))
           (error-at-point (and (eq command 'flycheck-error-list-goto-error)
                                (tabulated-list-get-id (car arguments)))))
      (prog1 (apply original arguments)
        (cond
         ((eq (current-buffer) listing)
          ;; Next and previous can visit the source in another window
          ;; while keeping the list selected.  Return can toggle a group.
          (when (and (or (/= start (point)) (/= tick (buffer-chars-modified-tick)))
                     (tabulated-list-get-id))
            (emacsvox-speak--present-source-line 'flycheck t)))
         ((and (flycheck-error-p error-at-point)
               (equal (flycheck-error-line error-at-point) (line-number-at-pos nil t)))
          (emacsvox--present-diagnostic-line 'flycheck nil nil)))))))

(defvar emacsvox-flycheck--related-visit nil
  "Whether the current related location command reached its target.")

(defun emacsvox-flycheck--related-location (location &rest _)
  "Check that Flycheck reached LOCATION before reporting a visit."
  (when (eq emacsvox-flycheck--related-visit 'pending)
    (let ((line (flycheck-related-location-line location)))
      (setq emacsvox-flycheck--related-visit
            (or (null line) (= (line-number-at-pos nil t) line))))))

(defun emacsvox-flycheck--related-command (command original &rest arguments)
  "Keep the location count and source line together for COMMAND.
Flycheck reports the count after ORIGINAL visits the target with ARGUMENTS."
  (if (not (ems-interactive-p command))
      (apply original arguments)
    (let* ((emacsvox-flycheck--related-visit 'pending)
           (outer emacsvox--message-presenter)
           count
           (emacsvox--message-presenter
            (lambda (args result)
              (or (and outer (funcall outer args result))
                  (when (and (eq t emacsvox-flycheck--related-visit)
                             (equal (car args) "Related location %d/%d")
                             (stringp result))
                    (when (and emacsvox-speak-messages (not inhibit-message)
                               (not (and (bound-and-true-p ems--message-filter)
                                         (string-match-p ems--message-filter result))))
                      (setq count result))
                    t)))))
      (prog1 (apply original arguments)
        (when (eq emacsvox-flycheck--related-visit t)
          (emacsvox--present-diagnostic-line 'flycheck count nil))))))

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

(defun emacsvox-flycheck--request-selected-p ()
  "Whether the pending check still belongs to the selected buffer."
  (if emacsvox-flycheck--request-list
      (and (eq (window-buffer) emacsvox-flycheck--request-list)
           (eq (current-buffer)
               (buffer-local-value 'flycheck-error-list-source-buffer (window-buffer))))
    (eq (current-buffer) (window-buffer))))

(defun emacsvox-flycheck--status (status)
  "Report a successful explicit check once, at its final STATUS.
Flycheck reports running again for a chained checker.  A new check
clears the previous results with a not-checked status first."
  (unless (eq status 'running)
    (remove-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status t)
    (when (prog1 (and (eq status 'finished) (emacsvox-flycheck--request-selected-p))
            (setq emacsvox-flycheck--request-list nil))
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
    (if (and (eq status 'not-checked) (bound-and-true-p flycheck-mode)
             (not (memq ems--interactive-fn-name '(flycheck-buffer flycheck-error-list-check-source))))
        (add-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status nil t)
      (setq emacsvox-flycheck--request-list nil))))

(defun emacsvox-flycheck--after-deferred-check (&rest _)
  "Forget a queued request that Flycheck declined without reporting a status."
  (when (and (not (bound-and-true-p flycheck-deferred-syntax-check))
             (memq #'emacsvox-flycheck--queued-status
                   (bound-and-true-p flycheck-status-changed-functions)))
    (remove-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--queued-status t)
    (setq emacsvox-flycheck--request-list nil)))

(defun emacsvox--advice-flycheck-buffer-after (&rest _)
  "Distinguish a running check from an immediate result or refusal."
  ;; The list runs the command in its source buffer without selecting it.
  (let ((list-buffer (and (ems-interactive-p 'flycheck-error-list-check-source)
                          (window-buffer))))
    (when (or list-buffer (ems-interactive-p 'flycheck-buffer))
      (pcase (bound-and-true-p flycheck-last-status-change)
        ('running
         (setq emacsvox-flycheck--request-list list-buffer)
         (if (bound-and-true-p flycheck-deferred-syntax-check)
             (progn
               (remove-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status t)
               (add-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--queued-status nil t))
           (add-hook 'flycheck-status-changed-functions #'emacsvox-flycheck--status nil t))
         (tts-speak "Checking buffer."))
        ('finished (emacsvox-icon 'task-done))))))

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
  (dolist (command '(flycheck-error-list-next-error flycheck-error-list-previous-error
                     flycheck-error-list-goto-error flycheck-error-list-toggle-group-at-point))
    (when (and (fboundp command) (not (advice-member-p 'emacsvox command)))
      (advice-add command :around (apply-partially #'emacsvox-flycheck--list-command command)
                  '((name . emacsvox)))))
  (when (fboundp 'flycheck-goto-related-location)
    (unless (advice-member-p 'emacsvox 'flycheck-goto-related-location)
      (advice-add 'flycheck-goto-related-location :after #'emacsvox-flycheck--related-location
                  '((name . emacsvox))))
    (dolist (command '(flycheck-error-list-visit-related-location flycheck-visit-related-location
                       flycheck-next-related-location flycheck-previous-related-location))
      (when (and (fboundp command) (not (advice-member-p 'emacsvox command)))
        (advice-add command :around (apply-partially #'emacsvox-flycheck--related-command command)
                    '((name . emacsvox))))))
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
