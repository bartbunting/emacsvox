;;; emacsvox-projectile.el --- PROJECTILE  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2007, 2011, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop projectile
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

;; PROJECTILE ==  @samp{M-x package-install projectile}.
;; Project management in Emacs.

;;; Code:

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function emacsvox-ibuffer--present-row "emacsvox-ibuffer")
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")
(defvar emacsvox-aural-submission-module)

;;;  Emacsvox Helpers:

(defun emacsvox-projectile-file-action ()
  "speak for file open actions."
  (let ((emacsvox-aural-submission-module 'projectile))
    (emacsvox-speak--destination 'open-object 'all)))

;;;  Speech-enable Interactive Commands:

(defvar emacsvox-projectile--advice nil
  "Current Projectile targets and their native advice functions.")
(setq emacsvox-projectile--advice nil)

(defun emacsvox--advice-projectile-vc-after (&rest _)
  "Read the version control view opened by Projectile."
  (when (ems-interactive-p 'projectile-vc)
    (emacsvox-projectile-file-action)))

(push '(projectile-vc :after emacsvox--advice-projectile-vc-after)
      emacsvox-projectile--advice)

(defun emacsvox-projectile--register-after-group (targets feedback)
  "Define and register after advice for TARGETS using FEEDBACK."
  (dolist (target targets)
    (let ((advice-function
           (intern (format "emacsvox--advice-%s-after" target))))
      (eval
       `(defun ,advice-function (&rest _)
          ,(format "Provide speech feedback after `%s'." target)
          (when (ems-interactive-p ',target)
            (,feedback))))
      (push (list target :after advice-function)
            emacsvox-projectile--advice))))

(defvar projectile-known-projects)

(defun emacsvox-projectile--remove-projects (original &rest arguments)
  "Cue projects removed by ORIGINAL with ARGUMENTS.
Projectile merges the on-disk list during cleanup, so check which
entries disappeared even when the total stayed the same."
  (let* ((command ems--interactive-fn-name)
         (before (and (memq command '(projectile-clear-known-projects
                                      projectile-cleanup-known-projects))
                      (ems-interactive-p command)
                      (copy-sequence projectile-known-projects))))
    (prog1 (apply original arguments)
      (when (and before (not (equal before projectile-known-projects))
                 (seq-difference before projectile-known-projects))
        (emacsvox-icon 'task-done)))))

(dolist (target '(projectile-cleanup-known-projects projectile-clear-known-projects))
  (push (list target :around #'emacsvox-projectile--remove-projects)
        emacsvox-projectile--advice))

;; Builds and searches report their own outcome when the process exits.
;; Commands run at the project root supply their own feedback too.
(defun emacsvox--advice-projectile-ibuffer-after (&rest _)
  "Read the selected row in the project's buffer list."
  (when (and (ems-interactive-p 'projectile-ibuffer)
             (derived-mode-p 'ibuffer-mode))
    (if (fboundp 'emacsvox-ibuffer--present-row)
        (emacsvox-ibuffer--present-row 'task-done)
      (emacsvox-speak--present-physical-line
       nil (list (emacsvox-aural-compatibility-icon 'task-done))))))

(push '(projectile-ibuffer :after emacsvox--advice-projectile-ibuffer-after)
      emacsvox-projectile--advice)

(add-hook 'projectile-find-file-hook 'emacsvox-projectile-file-action)

(defun emacsvox--advice-projectile-edit-dir-locals-after (&rest _)
  "Read the opened directory settings with the file cue."
  (when (ems-interactive-p 'projectile-edit-dir-locals)
    (let ((emacsvox-aural-submission-module 'projectile))
      (emacsvox-speak--present-physical-line
       nil (list (emacsvox-aural-compatibility-icon 'open-object))))))

(push '(projectile-edit-dir-locals :after
        emacsvox--advice-projectile-edit-dir-locals-after)
      emacsvox-projectile--advice)

(defun emacsvox-projectile--shell-feedback ()
  "Speak a newly opened Projectile shell."
  (emacsvox-speak-mode-line)
  (emacsvox-icon 'open-object))

(emacsvox-projectile--register-after-group
 '(projectile-run-shell projectile-run-eshell projectile-run-term)
 #'emacsvox-projectile--shell-feedback)

(defun emacsvox-projectile--install-advice ()
  "Install native advice after Projectile loads."
  (dolist (entry emacsvox-projectile--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target where function '((name . emacsvox)))))))

(with-eval-after-load 'projectile
  (emacsvox-projectile--install-advice))

(provide 'emacsvox-projectile)

;;; emacsvox-projectile.el ends here
