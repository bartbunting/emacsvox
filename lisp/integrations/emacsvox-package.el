;;; emacsvox-package.el --- Speech-enable PACKAGE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop package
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
;; PACKAGE == package.el
;; Manage Emacs packages.
;; This module speech-enables package.el with a few convenience commands.

;;   Required modules:
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'calendar)
(require 'package)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (package-help-section-name voice-lighten)
   (package-name voice-bolden)
   (package-description voice-lighten)
   (package-status-built-in voice-monotone-medium)
   (package-status-external voice-animate)
   (package-status-available voice-annotate)
   (package-status-new voice-brighten)
   (package-status-held voice-monotone-extra)
   (package-status-disabled voice-smoothen)
   (package-status-installed voice-lighten-extra)
   (package-status-dependency voice-monotone-medium)
   (package-status-unsigned voice-animate-extra)
   (package-status-incompat voice-animate-extra)
   (package-status-avail-obso voice-monotone-extra)
   ))

;;;  Additional Commands

(defvar emacsvox-last-message)
(declare-function emacsvox-speak--echo-result "emacsvox-speak-status"
                  (module text facts occasion &optional icon))

(defun emacsvox-package--summary (occasion)
  "Report the current package name, status cue and description for OCCASION."
  (let* ((entry (tabulated-list-get-entry))
         (name (propertize (car (aref entry 0)) 'personality 'voice-bolden-medium))
         ;; Mask first so the spoken replacement belongs to the same row.
         (text (propertize
                (emacsvox-aural--replay-copy (concat name ": " (aref entry 4)))
                emacsvox-aural-object-property (list 'package (line-beginning-position))))
         (facts (append '(:role field :field-kind summary)
                        (when (eq occasion 'navigation) '(:events (focus-entered)))
                        (when (memq (char-after (line-beginning-position)) '(?D ?I))
                          '(:states (marked)))))
         (icon (pcase (aref entry 2)
                 ("installed" 'select-object)
                 ("built-in" 'mark-object)
                 ("dependency" 'close-object)
                 ("obsolete" 'deselect-object)
                 ("incompat" 'alert-user)
                 (_ 'item))))
    ;; A deliberate review can repeat the previous message.  Keep
    ;; the normal message filters and the selected notification lane.
    (cl-flet ((report () (emacsvox-speak--echo-result 'package text facts occasion icon)))
      (if (equal (string-trim text) (bound-and-true-p emacsvox-last-message))
          (let ((emacsvox-last-message nil)) (report))
        (report)))))

(defun emacsvox-package-summarize-line ()
  "Succinct Summary."
  (interactive)
  (emacsvox-package--summary 'inspection))

(defun emacsvox-package-next-line ()
  "Move to next line and speak it."
  (interactive)
  (forward-line 1)
  (emacsvox-package--summary 'navigation))

(defun emacsvox-package-previous-line ()
  "Move to next line and speak it."
  (interactive)
  (forward-line -1)
  (emacsvox-package--summary 'navigation))

(defun emacsvox-package-mode-hook ()
  "Emacsvox setup hook for package-mode."
  (define-key package-menu-mode-map " " 'emacsvox-package-summarize-line)
  (define-key package-menu-mode-map "n" 'emacsvox-package-next-line)
  (define-key package-menu-mode-map "p" 'emacsvox-package-previous-line)
  (emacsvox-pronounce-add-local-entry
   emacsvox-pronounce-date-yyyymmdd-pattern
   (cons #'re-search-forward 'emacsvox-pronounce-yyyymmdd-date)))

(add-hook 'package-menu-mode-hook 'emacsvox-package-mode-hook)

;;;  Managing packages:

(defun emacsvox--advice-package-menu-describe-package-after (&rest _)
  "Speak displayed description."
  (when (ems-interactive-p 'package-menu-describe-package)
    (emacsvox-speak-help)))

(advice-add 'package-menu-describe-package :after
            #'emacsvox--advice-package-menu-describe-package-after)

(defvar emacsvox--message-presenter)

(defun emacsvox--advice-package-menu-execute-around (original &rest args)
  "Announce only the result of ORIGINAL with ARGS.
A successful operation returns its final message.  A declined
operation and a failed deletion both return nil.  Keep the errors
that Package Menu reports while progress messages are silent."
  (let* (errors
         (outer (bound-and-true-p emacsvox--message-presenter))
         (result
          (ems-with-messages-silenced
            (let ((emacsvox--message-presenter
                   (lambda (arguments text)
                     (if (and (stringp text)
                              ;; Emacs 30 prints the error object, 31 its description.
                              (member (car arguments)
                                      '("Error trying to delete `%s': %S"
                                        "Error trying to delete `%s': %s")))
                         (push (emacsvox-aural--replay-copy text) errors)
                       (and outer (funcall outer arguments text))))))
              (apply original args))))
         (report (cond (errors (string-join (nreverse errors) "\n"))
                       ((stringp result) (emacsvox-aural--replay-copy result)))))
    (when report
      (emacsvox-aural-submit
       report :module 'package :occasion 'state-change
       :facts (if errors '(:events (operation-failed)) '(:events (operation-completed)))
       :interruption-policy (if tts-stop-immediately 'lane 'none))
      (setq emacsvox-last-message report))
    result))

(advice-add 'package-menu-execute :around
            #'emacsvox--advice-package-menu-execute-around)

(cl-loop
 for target in
 '(
   package-menu-mark-delete package-menu-mark-install package-show-package-list
   package-menu-mark-unmark package-menu-backup-unmark)
 for function = (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(progn
     (defun ,function (&rest _)
       "Speak and cue an interactive Package menu marking command."
       (when (ems-interactive-p ',target)
         (emacsvox-speak-line)
         (emacsvox-icon 'mark-object)))
     (advice-add
      ',target :after #',function '((name . emacsvox))))))

;;;  Advice Upgrade:

(defun emacsvox--advice-package-menu-mark-upgrades-after (&rest _)
  "Speak list of packages we marked for upgrading."
  (when (ems-interactive-p 'package-menu-mark-upgrades)
    (let ((upgrades (package-menu--find-upgrades)))
      (when upgrades
        (tts-notify (format "%s" (mapcar #'car upgrades)))))))

(advice-add 'package-menu-mark-upgrades :after
            #'emacsvox--advice-package-menu-mark-upgrades-after)

(provide 'emacsvox-package)

;;; emacsvox-package.el ends here
