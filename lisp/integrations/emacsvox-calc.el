;;; emacsvox-calc.el --- Speech enable Calc   -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, calculator, accessibility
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
;; Read the top stack entry after an interactive calculation.  A keyboard
;; macro announces its final result once.  Use Calc's one-line notation
;; for expressions such as stacked fractions.
;;; Code:

;;  required modules
(require 'emacsvox-preamble)
(require 'calc)

;;;   advice calc interaction 

(defun emacsvox--advice-calc-dispatch-after (&rest _)
  "speak."
  (when (ems-interactive-p 'calc-dispatch)
    (emacsvox-icon 'open-object)))

(advice-add 'calc-dispatch :after
            #'emacsvox--advice-calc-dispatch-after)

(defun emacsvox--advice-calc-quit-after (&rest _)
  "Announce the buffer that becomes current when calc is quit."
  (when (ems-interactive-p 'calc-quit)
    (emacsvox-icon 'close-object) (emacsvox-speak-mode-line)))

(advice-add 'calc-quit :after #'emacsvox--advice-calc-quit-after)

;;;   speak output 

(defvar emacsvox-calc--running nil
  "Non-nil while the outer Calc command owns result feedback.")

(defun emacsvox-calc--stack-buffer ()
  "Return the stack Calc would use, without creating one."
  (unless calc-embedded-info
    (let ((buffer (cond ((derived-mode-p 'calc-mode) (current-buffer))
                        (calc-main-buffer calc-main-buffer)
                        (t (get-buffer "*Calculator*")))))
      (when (and (buffer-live-p buffer)
                 (with-current-buffer buffer (derived-mode-p 'calc-mode)))
        buffer))))

(defun emacsvox-calc--result ()
  "Read the whole top entry, including a vertically displayed expression."
  (save-excursion
    (calc-cursor-stack-index 1)
    (let* ((start (point))
           (end (progn (calc-cursor-stack-index 0) (1- (point))))
           (text (emacsvox-aural-source-substring start end)))
      ;; Calc uses this flat notation for the trail.  Keep the displayed
      ;; source when rearranging it could discard speech or privacy marks.
      (if (or (not (string-search "\n" text))
              (emacsvox-aural--marked-string-p text)
              (text-property-not-all 0 (length text) 'personality nil text)
              (text-property-not-all 0 (length text)
                                     emacsvox-aural-source-invisible-property nil text))
          text
        (condition-case nil
            (math-format-flat-expr (calc-top 1 'full) 0)
          (error text))))))

(defun emacsvox-calc--present (buffer icon)
  "Present the result in stack BUFFER with ICON."
  (with-current-buffer buffer
    (tts-with-punctuations 'all
      (emacsvox-aural-submit
       (if (zerop (calc-stack-size)) "Stack empty" (emacsvox-calc--result))
       :module 'calc :occasion 'inspection
       :interruption-policy (if tts-stop-immediately 'lane 'none)
       :compatibility-actions (list (emacsvox-aural-compatibility-icon icon))))))

(defun emacsvox-calc--run (original args icon)
  "Run ORIGINAL with ARGS once and use ICON for its final stack change."
  (let* ((emacsvox-calc--running t)
         (buffer (and icon (emacsvox-calc--stack-buffer)))
         (tick (and buffer (buffer-chars-modified-tick buffer)))
         (emacsvox-speak-messages nil))
    (prog1 (apply original args)
      (when (and (buffer-live-p buffer)
                 (/= tick (buffer-chars-modified-tick buffer)))
        (emacsvox-calc--present buffer icon)))))

(defun emacsvox--advice-calc-call-last-kbd-macro-around (original &rest args)
  "Present the final result of an interactive Calc keyboard macro."
  (emacsvox-calc--run
   original args
   (and (not emacsvox-calc--running)
        (ems-interactive-p 'calc-call-last-kbd-macro) 'task-done)))

(with-eval-after-load 'calc-prog
  (advice-add 'calc-call-last-kbd-macro :around
              #'emacsvox--advice-calc-call-last-kbd-macro-around))

(defun emacsvox--advice-calc-do-around (original &rest args)
  "Read the stack changed by an interactive calculation."
  (let ((command ems--interactive-fn-name))
    (emacsvox-calc--run
     original args
     (and (not emacsvox-calc--running)
          (symbolp command)
          (or (memq command '(calcDigit-start quick-calc))
              (string-prefix-p "calc-" (symbol-name command)))
          'select-object))))

(advice-add 'calc-do :around #'emacsvox--advice-calc-do-around)

(defun emacsvox--advice-calc-trail-here-after (&rest _)
  "Announce a trail selection outside a calculation."
  (unless emacsvox-calc--running
    (emacsvox-speak-line)
    (emacsvox-icon 'select-object)))

(advice-add 'calc-trail-here :after
            #'emacsvox--advice-calc-trail-here-after)

(provide 'emacsvox-calc)

;;; emacsvox-calc.el ends here
