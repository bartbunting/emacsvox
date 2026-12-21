;;; emacsvox-embark.el --- Speech-enable EMBARK  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop embark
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
;; EMBARK == Context actions framework.
;; This module speech-enables embark.
;; Embark provides a context-action framework for Emacs, similar to a
;; right-click menu.  It works with vertico/consult for completion actions.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'embark nil 'noerror)

;;;  Forward Declarations:

(declare-function embark-act "embark" (&optional arg))
(declare-function embark-dwim "embark" (&optional arg))
(declare-function embark-collect "embark" nil)
(declare-function embark-export "embark" nil)
(declare-function embark-become "embark" nil)
(defvar embark-indicators)
(defvar embark-prompter)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (embark-keybinding voice-animate)
   (embark-target voice-bolden)))

(defvar embark--type)
(defvar embark-collect-mode-hook)
(defvar embark-after-export-hook)
(defvar emacsvox-speak--header-name)
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox-speak--remember-name "emacsvox-speak-status")

(defun emacsvox-embark--title-field ()
  "Return the protected field Embark includes in its destination name."
  (cond
   ((not (minibufferp))
    (when (fboundp 'emacsvox--protect-buffer-name)
      (let* ((name (buffer-name)) (field (emacsvox--protect-buffer-name name)))
        (unless (eq field name) field))))
   ((emacsvox-aural--masked-completion-p (minibuffer-prompt-end) (point-max))
    (let ((field (minibuffer-contents-no-properties))
          (masked (emacsvox-aural--mask-passwords
                   (emacsvox-aural-source-substring (minibuffer-prompt-end) (point-max)))))
      (pcase-dolist (`(,from ,to ,props) (object-intervals masked))
        (when-let* ((kind (plist-get props 'emacsvox-aural--masked-password)))
          (put-text-property from to 'emacsvox-aural--password-source kind field)))
      field))))

(defun emacsvox-embark--remember-title (field)
  "Restore the exact FIELD at the end of an Embark result title.
A duplicate name may end with a number added by Emacs."
  (when (and field (fboundp 'emacsvox-speak--remember-name))
    (save-match-data
      (let ((name (buffer-name)) (case-fold-search nil))
        (when (string-match (concat (regexp-quote field) "\\*\\(?:<[0-9]+>\\)?\\'") name)
          (setq emacsvox-speak--header-name
                (concat (substring name 0 (match-beginning 0))
                        field (substring name (+ (match-beginning 0) (length field)))))
          (emacsvox-speak--remember-name emacsvox-speak--header-name))))))

(defvar emacsvox-embark--announce-collection nil
  "Non-nil during an explicit collection or a fallback from Export.")

(declare-function embark--run-after-command "embark" (fn &rest args))

(defun emacsvox-embark--result (buffer &optional export)
  "Confirm the collection displayed in BUFFER, or a completed EXPORT."
  (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
    (with-current-buffer buffer
      (let ((name (if (fboundp 'emacsvox--protect-buffer-name)
                      (emacsvox--protect-buffer-name (buffer-name))
                    (emacsvox-aural--feedback-buffer-name))))
        (emacsvox-aural-submit
         (concat (if export "Exported to " "Collected into ") name)
         :module 'embark :occasion 'notification :interruption-policy 'lane
         :compatibility-actions
         (list (emacsvox-aural-compatibility-icon
                (if export 'task-done 'open-object))))))))

(defun emacsvox-embark--protect-collection (original &rest arguments)
  "Keep title marks and announce the buffer returned by ORIGINAL with ARGUMENTS."
  (let* ((field (emacsvox-embark--title-field))
         (embark-collect-mode-hook
          (if field (cons (lambda () (emacsvox-embark--remember-title field))
                          embark-collect-mode-hook)
            embark-collect-mode-hook))
         (buffer (apply original arguments)))
    (when emacsvox-embark--announce-collection
      ;; Embark runs the last callback first.  Register before the
      ;; native pop-to-buffer so feedback follows the prompt exit.
      (if (and (minibufferp) (fboundp 'embark--run-after-command))
          (embark--run-after-command #'emacsvox-embark--result buffer)
        (emacsvox-embark--result buffer)))
    buffer))

(defun emacsvox-embark--protect-buffer-rows (&rest _)
  "Carry title masks on printed buffer names without changing row targets."
  (when (and (eq embark--type 'buffer) (fboundp 'emacsvox--protect-buffer-name))
    (dolist (entry tabulated-list-entries)
      (when-let* ((name (car entry)) ((stringp name))
                  (cell (aref (cadr entry) 0))
                  ((equal name (car-safe cell))))
        (setcar cell (emacsvox--protect-buffer-name (car cell)))))))

;;;  Advice Interactive Commands:

(defun emacsvox--advice-embark-act-after (&rest _)
  "Announce action completed."
  (when (ems-interactive-p 'embark-act)
    (emacsvox-icon 'button)
    (emacsvox-speak-mode-line)))

(defun emacsvox--advice-embark-dwim-after (&rest _)
  "Announce default action taken."
  (when (ems-interactive-p 'embark-dwim)
    (emacsvox-icon 'button)
    (emacsvox-speak-mode-line)))

(defun emacsvox--advice-embark-collect-around (original &rest arguments)
  "Identify an explicit collection before ORIGINAL can leave the prompt."
  (let ((emacsvox-embark--announce-collection
         (or (ems-interactive-p 'embark-collect) emacsvox-embark--announce-collection)))
    (apply original arguments)))

(defun emacsvox--advice-embark-export-around (original &rest arguments)
  "Give the result of ORIGINAL with ARGUMENTS after the export is displayed."
  (let* ((announce (ems-interactive-p 'embark-export))
         (emacsvox-embark--announce-collection announce)
         (field (emacsvox-embark--title-field))
         (embark-after-export-hook
          (if (or announce field)
              (cons (lambda ()
                      (emacsvox-embark--remember-title field)
                      (when announce (emacsvox-embark--result (current-buffer) t)))
                    embark-after-export-hook)
            embark-after-export-hook)))
    (apply original arguments)))

(defun emacsvox--advice-embark-become-after (&rest _)
  "Announce mode change."
  (when (ems-interactive-p 'embark-become)
    (emacsvox-icon 'select-object)
    (emacsvox-speak-mode-line)))

(defconst emacsvox-embark--advice
  '((embark--collect :around emacsvox-embark--protect-collection)
    (embark-collect--format-entries :after emacsvox-embark--protect-buffer-rows)
    (embark-act :after emacsvox--advice-embark-act-after)
    (embark-dwim :after emacsvox--advice-embark-dwim-after)
    (embark-collect :around emacsvox--advice-embark-collect-around)
    (embark-export :around emacsvox--advice-embark-export-around)
    (embark-become :after emacsvox--advice-embark-become-after))
  "Current Embark targets and their native advice functions.")

(defun emacsvox-embark--install-advice ()
  "Install native advice for loaded Embark commands."
  (dolist (entry emacsvox-embark--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox-embark)))))))

(with-eval-after-load 'embark
  (emacsvox-embark--install-advice))

(emacsvox-embark--install-advice)

(provide 'emacsvox-embark)

;;; emacsvox-embark.el ends here
