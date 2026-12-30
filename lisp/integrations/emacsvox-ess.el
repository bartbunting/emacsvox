;;; emacsvox-ess.el --- Speech-enable ESS -*- lexical-binding: t; -*- 

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop Statistics, R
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
;; ESS == Emacs Speaks Statistics
;; This module makes ESS speak.
;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)

(declare-function emacsvox--marked-lines-after "emacsvox-advice")
(declare-function emacsvox--restriction-around "emacsvox-advice")
(declare-function emacsvox-post-self-insert-hook "emacsvox-speak-characters")
(defvar ess-language)

;;;  Editing

(defvar emacsvox-ess--advice nil
  "Current ESS targets and their native advice functions.")
(setq emacsvox-ess--advice nil)

(defun emacsvox--advice-ess-indent-command-after (&rest _)
  "Speak the line after interactive ESS indentation."
  (when (ems-interactive-p 'ess-indent-command)
    (emacsvox-speak-line)))

(push '(ess-indent-command :after
        emacsvox--advice-ess-indent-command-after)
      emacsvox-ess--advice)

(defun emacsvox--advice-ess-smart-underscore-around
    (original &rest args)
  "Echo the operator or literal key inserted by ORIGINAL with ARGS.
ESS can remove surrounding spaces or replace an operator with one key.
Other languages delegate to the usual self insertion hook."
  (if (not (and (or (ems-interactive-p 'ess-insert-assign)
                    (ems-interactive-p 'ess-smart-underscore))
                (equal ess-language "S")))
      (apply original args)
    (let* ((source (current-buffer)) start finish
           (observe (lambda (beg end _old)
                      (when (eq source (current-buffer))
                        (setq start beg finish end)))))
      (prog1 (let ((after-change-functions (cons observe after-change-functions)))
               (apply original args))
        (when (and start (eq source (current-buffer)) (= finish (point))
                   (< start finish))
          (cond
           ((= finish (1+ start))
            (let ((last-command-event (char-before))) (emacsvox-post-self-insert-hook)))
           (emacsvox-character-echo
            (tts-speak (emacsvox-aural-source-substring start finish)))))))))

(dolist (target '(ess-insert-assign ess-smart-underscore))
  (push (list target :around #'emacsvox--advice-ess-smart-underscore-around)
        emacsvox-ess--advice))

;;;  Structure commands 

(defun emacsvox-ess--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function) emacsvox-ess--advice))))

(dolist (target '(ess-goto-beginning-of-function-or-para
                  ess-goto-end-of-function-or-para
                  ess-beginning-of-function ess-end-of-function))
  (push (list target :around
              (apply-partially #'emacsvox--code-movement-around
                               'ess target 'large-movement 'before))
        emacsvox-ess--advice))

(defun emacsvox--advice-ess-mark-function-after (&rest _)
  "Count the lines ESS selected in a function or paragraph."
  (emacsvox--marked-lines-after 'ess-mark-function-or-para "block")
  (emacsvox--marked-lines-after 'ess-mark-function "block"))

(dolist (target '(ess-mark-function-or-para ess-mark-function))
  (push (list target :after #'emacsvox--advice-ess-mark-function-after)
        emacsvox-ess--advice))

(defun emacsvox-ess--narrow (original &rest args)
  "Describe the bounds left by ORIGINAL with ARGS."
  (emacsvox--restriction-around 'ess-narrow-to-defun-or-para original args))

(push '(ess-narrow-to-defun-or-para :around emacsvox-ess--narrow)
      emacsvox-ess--advice)

(defun emacsvox--advice-ess-indent-exp-after (&rest _)
  "Report indenting an ESS expression."
  (when (ems-interactive-p 'ess-indent-exp)
    (emacsvox-icon 'fill-object)
    (message "Indented current s expression ")))

(push '(ess-indent-exp :after emacsvox--advice-ess-indent-exp-after)
      emacsvox-ess--advice)

;;;  Evaluators

(defun emacsvox-ess--evaluation-feedback ()
  "Confirm evaluation of ESS code."
  (emacsvox-icon 'select-object))

(emacsvox-ess--register-after-group
 '(ess-eval-function ess-eval-buffer
   ess-eval-function-and-go ess-eval-buffer-and-go
   ess-eval-line ess-eval-line-and-go
   ess-eval-paragraph ess-eval-paragraph-and-go
   ess-eval-paragraph-and-step
   ess-eval-region ess-eval-region-and-go
   ess-eval-line-and-step ess-eval-function-or-paragraph-and-step)
 #'emacsvox-ess--evaluation-feedback)

;;;  Switchers

(defun emacsvox--advice-ess-display-help-on-object-after (&rest _)
  "Announce help."
  (when (ems-interactive-p 'ess-display-help-on-object)
    (emacsvox-icon 'help) (message "Displayed help in other window.")))

(push '(ess-display-help-on-object :after
        emacsvox--advice-ess-display-help-on-object-after)
      emacsvox-ess--advice)

(defun emacsvox-ess--switch-feedback ()
  "Speak after switching between ESS buffers."
  (emacsvox-icon 'select-object)
  (emacsvox-speak-mode-line))

(emacsvox-ess--register-after-group
 '(ess-switch-to-ESS ess-switch-to-end-of-ESS)
 #'emacsvox-ess--switch-feedback)

(defconst emacsvox-ess--removed-targets
  '(ess-electric-brace ess-eval-chunk ess-eval-chunk-and-go
    ess-switch-to-ess)
  "Obsolete ESS commands removed or renamed in current releases.")

(defun emacsvox-ess--install-advice ()
  "Install native advice for currently loaded ESS features."
  (dolist (entry emacsvox-ess--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(dolist (feature '(ess-site ess-mode ess-inf ess-help))
  (eval
   `(with-eval-after-load ',feature
      (emacsvox-ess--install-advice))))

;;;  set up programming mode:

(add-hook 'ess-mode-hook 'emacsvox-setup-programming-mode)

(provide 'emacsvox-ess)

;;; emacsvox-ess.el ends here
