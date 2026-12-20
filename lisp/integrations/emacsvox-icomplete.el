;;; emacsvox-icomplete.el --- Speech for Icomplete and Fido  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, completion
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

;; Use the choices Emacs displays in the minibuffer.  Fido also lets
;; you close a buffer or delete a file from the list.

;;; Code:

(require 'cl-lib)
(require 'icomplete)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)

(declare-function emacsvox--completion-field-mask "emacsvox-advice-input")
(declare-function emacsvox--protect-buffer-name "emacsvox-advice-input")
(declare-function emacsvox--protect-default-choice "emacsvox-advice-input")

(defun emacsvox-icomplete--choice (name category)
  "Keep input, title and default masks on a speech copy of NAME in CATEGORY."
  (let ((mask (emacsvox--completion-field-mask (point-max))))
    (cond
     (mask (propertize name 'emacsvox-aural--password-source mask))
     ((eq category 'buffer)
      (emacsvox--protect-buffer-name (emacsvox--protect-default-choice name)))
     (t (emacsvox--protect-default-choice name)))))

(defun emacsvox-icomplete--no-match ()
  "Report an empty completion list."
  (emacsvox-aural-submit
   "No match" :module (if fido-mode 'fido 'icomplete) :occasion 'state-change
   :facts '(:role candidate :completion-index -1 :events (operation-failed))
   :delivery-policy (unless tts-stop-immediately 'ordered)
   :interruption-policy (if tts-stop-immediately 'lane 'none)))

(defun emacsvox-icomplete--removal-result (name buffer)
  "Report the result of trying to remove NAME, optionally a live BUFFER."
  (let ((refused (buffer-live-p buffer)))
    (emacsvox-aural-submit
     (if refused "Buffer still open" (concat (if buffer "Closed " "Deleted ") name))
     :module 'fido :occasion 'state-change
     :facts (list :role 'candidate
                  :events (if refused '(operation-failed) '(operation-completed)))
     :compatibility-actions
     (unless refused
       (list (emacsvox-aural-compatibility-icon
              (if buffer 'close-object 'delete-object)))))))

(defun emacsvox-icomplete--remove (original name category)
  "Confirm removal of NAME in CATEGORY and report how ORIGINAL finished."
  (let* ((buffer (and (eq category 'buffer) (get-buffer name)))
         (choice (emacsvox-icomplete--choice name category))
         (ask (symbol-function 'yes-or-no-p))
         (emacsvox-aural-submission-module 'fido)
         asked accepted)
    ;; Fido discards both the answer and the operation's return value.
    ;; A buffer may ask further questions before allowing the kill.
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (prompt)
                 (if asked (funcall ask prompt)
                   (setq asked t)
                   (when-let* ((start (cl-search name prompt :from-end t)))
                     (setq prompt (concat (substring prompt 0 start) choice
                                          (substring prompt (+ start (length name))))))
                   (setq accepted (funcall ask prompt))))))
      (prog1 (funcall original)
        (when accepted
          (emacsvox-icomplete--removal-result choice buffer))))))

(defun emacsvox-icomplete--kill (original)
  "Let ORIGINAL edit input or confirm removal of an existing Fido choice."
  (if (not (and (minibufferp) (ems-interactive-p 'icomplete-fido-kill)
                (>= (point) (icomplete--field-end))))
      (funcall original)
    (let ((name (car-safe (completion-all-sorted-completions)))
          (category (icomplete--category)))
      (cond
       ((not name) (emacsvox-icomplete--no-match) nil)
       ((memq category '(buffer file project-file))
        (emacsvox-icomplete--remove original name category))
       (t (funcall original))))))

(advice-add 'icomplete-fido-kill :around #'emacsvox-icomplete--kill)

(provide 'emacsvox-icomplete)
;;; emacsvox-icomplete.el ends here
