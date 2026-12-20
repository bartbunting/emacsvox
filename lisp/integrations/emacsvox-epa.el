;;; emacsvox-epa.el --- Speech-enable GPG Helper  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop epa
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
;; EPA == EasyPG Assistant
;; Integrate GPG functionality into Emacs.
;; Speech-enable all interactive commands.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'epa)
(require 'epa-dired)
(require 'epa-file)
(require 'epa-mail)

;;;  Map Faces:
(voice-setup-add-map
 '(
   (epa-validity-high voice-animate)
   (epa-validity-medium voice-smoothen)
   (epa-validity-low voice-smoothen-extra)
   (epa-validity-disabled voice-monotone-extra)
   (epa-string voice-lighten)
   (epa-mark voice-bolden)
   (epa-field-name voice-smoothen)
   (epa-field-body voice-animate)))

;;;  Advice Interactive Commands:

(defmacro emacsvox-epa--define-operation-advice (targets)
  "Define native operation advice for each command in TARGETS."
  (declare (indent 1) (debug (sexp)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-around" target))))
            `(progn
               (defun ,function (orig-fun &rest args)
                 "Run the EPA operation quietly and cue interactive completion."
                 (ems-with-messages-silenced
                   (let ((result (apply orig-fun args)))
                     (when (ems-interactive-p ',target)
                       (emacsvox-icon 'task-done))
                     result)))
               (advice-add ',target :around #',function))))
        targets)))

(emacsvox-epa--define-operation-advice
    (epa-progress-callback-function
     epa-mail-verify
     epa-mail-import-keys
     epa-file-select-keys
     epa-insert-keys
     epa-verify-region
     epa-verify-file
     epa-verify-cleartext-in-region
     epa-sign-region
     epa-sign-file
     epa-mail-sign
     epa-mail-encrypt
     epa-mail-decrypt
     epa-import-keys-region
     epa-import-keys
     epa-import-armor-in-region
     epa-export-keys
     epa-decrypt-region
     epa-decrypt-file
     epa-decrypt-armor-in-region
     epa-encrypt-file
     epa-encrypt-region
     epa-dired-do-verify
     epa-dired-do-sign
     epa-dired-do-encrypt
     epa-dired-do-decrypt))

(defvar emacsvox-aural-submission-module)
(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-epa--chooser-ready ()
  "Read the EasyPG selection prompt when its command loop starts."
  (remove-hook 'post-command-hook #'emacsvox-epa--chooser-ready t)
  (when (and (eq epa-exit-buffer-function #'abort-recursive-edit)
             (eq (current-buffer) (window-buffer)))
    (let ((emacsvox-aural-submission-module 'epa))
      (emacsvox-speak--present-physical-line
       nil (list (emacsvox-aural-compatibility-icon 'open-object)) 'epa-chooser))))

(defun emacsvox-epa--prepare-list ()
  "Wait for EasyPG to populate a new or reused key list.
The ordinary listing commands announce their own destination.  The
chooser installs its exit function just before entering recursive edit."
  (add-hook 'post-command-hook #'emacsvox-epa--chooser-ready nil t))

(add-hook 'epa-key-list-mode-hook #'emacsvox-epa--prepare-list)

(defun emacsvox--advice-epa-delete-keys-after (&rest _)
  "speak."
  (when (ems-interactive-p 'epa-delete-keys)
    (emacsvox-icon 'delete-object)))

(advice-add 'epa-delete-keys :after
            #'emacsvox--advice-epa-delete-keys-after)

(defun emacsvox--advice-epa-exit-buffer-around (original &rest args)
  "Announce the destination if ORIGINAL with ARGS leaves the EasyPG view."
  (let ((source (and (ems-interactive-p 'epa-exit-buffer) (current-buffer))))
    (prog1 (apply original args)
      (when (and source (not (eq source (window-buffer))))
        (let ((emacsvox-aural-submission-module 'epa))
          (emacsvox-speak--destination 'close-object 'all))))))

(advice-add 'epa-exit-buffer :around #'emacsvox--advice-epa-exit-buffer-around)

(defmacro emacsvox-epa--define-after-advice
    (targets docstring &rest body)
  "Define native after advice for TARGETS using DOCSTRING and BODY."
  (declare (indent 2) (debug (sexp stringp body)))
  `(progn
     ,@(mapcar
        (lambda (target)
          (let ((function
                 (intern (format "emacsvox--advice-%s-after" target))))
            `(progn
               (defun ,function (&rest _)
                 ,docstring
                 (when (ems-interactive-p ',target)
                   ,@body))
               (advice-add ',target :after #',function))))
        targets)))

(emacsvox-epa--define-after-advice
    (epa-mail-mode
     epa-global-mail-mode
     epa-file-disable
     epa-file-enable)
    "Leave the mode confirmation to EasyPG and keep the activation cue."
  (let ((emacsvox-aural-submission-module 'epa))
    (emacsvox-icon 'button)))

(emacsvox-epa--define-after-advice
    (epa-list-keys epa-list-secret-keys)
    "Announce an EPA key list."
  (when (eq (window-buffer) epa-keys-buffer)
    (let ((emacsvox-aural-submission-module 'epa))
      (emacsvox-speak--destination 'open-object 'all))))

(defun emacsvox-epa--mark (target original args)
  "Run TARGET's ORIGINAL with ARGS and follow the mark actually changed.
Both marking commands reverse their action with a prefix.  They also
advance to the next line when the mark was already in the requested state."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((start (line-beginning-position))
           (before (eq (char-after start) ?*)))
      (prog1 (apply original args)
        (let* ((after (eq (char-after start) ?*))
               (cue (unless (eq before after)
                      (if after 'mark-object 'unmark-object)))
               (actions (when cue (list (emacsvox-aural-compatibility-icon cue))))
               (emacsvox-aural-submission-module 'epa))
          (cond
           ((not (eobp))
            (let ((emacsvox-aural-submission-facts '(:events (focus-entered))))
              (emacsvox-speak--present-physical-line
               nil actions (list 'epa 'row (line-beginning-position)))))
           (cue
            (emacsvox-aural-submit-actions
             :module 'epa :occasion 'state-change :facts '(:events (operation-completed))
             :compatibility-actions actions))))))))

(defun emacsvox--advice-epa-mark-key-around (original &rest args)
  "Observe the effect of ORIGINAL with ARGS for a mark command."
  (emacsvox-epa--mark 'epa-mark-key original args))

(advice-add 'epa-mark-key :around #'emacsvox--advice-epa-mark-key-around)

(defun emacsvox--advice-epa-unmark-key-around (original &rest args)
  "Observe the effect of ORIGINAL with ARGS for an unmark command."
  (emacsvox-epa--mark 'epa-unmark-key original args))

(advice-add 'epa-unmark-key :around #'emacsvox--advice-epa-unmark-key-around)

(provide 'emacsvox-epa)

;;; emacsvox-epa.el ends here
