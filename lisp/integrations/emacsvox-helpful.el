;;; emacsvox-helpful.el --- Speech-enable HELPFUL  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop helpful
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
;; HELPFUL == Better *Help* buffers.
;; Speech-enable helpful to provide auditory feedback for
;; richer help buffers showing source, references, and more.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-aural-submission)
(require 'emacsvox-advice-help)
(require 'helpful nil 'noerror)

;;;  Map Faces:

(voice-setup-add-map
 '(
   (helpful-heading voice-bolden)
   (helpful-button voice-animate)
   (helpful-key-binding voice-lighten)))

;;; Printed settings and buffer labels

(defvar helpful--sym)

(defun emacsvox-helpful--value (original symbol value)
  "Keep current and original VALUE marks after ORIGINAL formats SYMBOL."
  (let ((safe (emacsvox--help-safe-value value)))
    (emacsvox--help-printed-text
     (funcall original symbol safe) safe (get symbol 'emacsvox-sensitive))))

(defun emacsvox-helpful--printed (original value)
  "Keep marks on VALUE when ORIGINAL prints a symbol property or source."
  (let* ((safe (emacsvox--help-safe-value value))
         (sensitive
          (and (symbolp helpful--sym) (get helpful--sym 'emacsvox-sensitive)
               (cl-some (lambda (property) (eq value (get helpful--sym property)))
                        '(standard-value saved-value customized-value theme-value)))))
    (emacsvox--help-printed-text (funcall original safe) safe sensitive)))

(defun emacsvox-helpful--button (original text type &rest props)
  "Retain buffer title marks on the button ORIGINAL builds from TEXT, TYPE and PROPS."
  (let ((button (apply original text type props)))
    (if-let* (((eq type 'helpful-buffer-button))
              (buffer (plist-get props 'buffer))
              ((buffer-live-p buffer)))
        (emacsvox--help-printed-text button (emacsvox-aural--spoken-buffer-name buffer))
      button)))

;;;  Advice Interactive Commands:

(defvar helpful-switch-buffer-function)
(declare-function emacsvox--present-code-line "emacsvox-advice-editing")
(declare-function emacsvox--code-movement-around "emacsvox-advice-editing")

(defconst emacsvox-helpful--help-targets
  '(helpful-callable helpful-function helpful-macro helpful-command
    helpful-variable helpful-key helpful-symbol helpful-at-point)
  "Helpful commands that display a help buffer.")

(defun emacsvox-helpful--display (target original &rest args)
  "Read the page displayed by TARGET when ORIGINAL runs with ARGS.
The display function can show a side window without selecting it."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((show helpful-switch-buffer-function) page
           (helpful-switch-buffer-function
            (lambda (buffer)
              (let ((helpful-switch-buffer-function show))
                (prog1 (funcall show buffer)
                  (setq page (get-buffer buffer)))))))
      (prog1 (apply original args)
        (when (and (buffer-live-p page) (get-buffer-window page t))
          (with-current-buffer page
            (save-excursion
              (goto-char (point-min))
              (emacsvox--present-code-line 'helpful 'help))))))))

(defun emacsvox-helpful--kill (original &rest args)
  "Announce the Helpful buffers actually closed by ORIGINAL with ARGS."
  (if (not (ems-interactive-p 'helpful-kill-buffers))
      (apply original args)
    (let ((before (cl-loop for buffer in (buffer-list)
                           when (eq (buffer-local-value 'major-mode buffer) 'helpful-mode)
                           collect buffer)))
      (prog1 (apply original args)
        (let ((closed (cl-count-if-not #'buffer-live-p before)))
          (when (> closed 0)
            (emacsvox-aural-submit
             (if (= closed (length before)) "Help buffers closed"
               (format "Closed %d Help buffer%s" closed (if (= closed 1) "" "s")))
             :module 'helpful :occasion 'state-change
             :interruption-policy (if tts-stop-immediately 'lane 'none)
             :compatibility-actions (list (emacsvox-aural-compatibility-icon 'close-object)))))))))

(defconst emacsvox-helpful--advice
  '((helpful--format-value :around emacsvox-helpful--value)
    (helpful--pretty-print :around emacsvox-helpful--printed)
    (helpful--button :around emacsvox-helpful--button)
    (helpful-kill-buffers :around emacsvox-helpful--kill))
  "Advice for Helpful values, buttons and closing pages.")

(defun emacsvox-helpful--install-advice ()
  "Install native advice after Helpful loads."
  (dolist (target emacsvox-helpful--help-targets)
    (when (fboundp target)
      (advice-add target :around (apply-partially #'emacsvox-helpful--display target)
                  '((name . emacsvox)))))
  (when (fboundp 'helpful-visit-reference)
    (advice-add 'helpful-visit-reference :around
                (apply-partially #'emacsvox--code-movement-around
                                 'helpful 'helpful-visit-reference 'large-movement 'before)
                '((name . emacsvox))))
  (dolist (entry emacsvox-helpful--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'helpful
  (emacsvox-helpful--install-advice))

(provide 'emacsvox-helpful)

;;; emacsvox-helpful.el ends here
